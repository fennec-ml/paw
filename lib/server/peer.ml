(* The other side of one connection. All that goes there and comes from there passes here, below TLS, so that it can be seen whether
   it goes on. What counts is that, and not how long it takes: a phone with a bad connection may take an hour for a large file. But one
   that takes nothing at all would hold its place in the server, and all that its answer is made from, for as long as it likes. *)

exception Gone

type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type t = {
  socket : socket;
  direct : Poller.socket option; (* the same one, if it is one of the system *)
  mutable ahead : Cstruct.t; (* what has been looked at, and is still to be read *)
  mutable came : int;
  mutable taken : int;
  mutable sending : int;
}

let came t = t.came
let receive t into = match t.direct with Some socket -> Poller.read socket into | None -> Eio.Flow.single_read t.socket into

(* What a domain reads into. Nothing else runs between the reading and the copying. *)
let scratch = Domain.DLS.new_key (fun () -> Cstruct.create (64 * 1024))

let some t =
  let text =
    if not (Cstruct.is_empty t.ahead) then Cstruct.to_string t.ahead
    else begin
      let into = if t.direct = None then Cstruct.create 4096 else Domain.DLS.get scratch in
      let n = receive t into in
      t.came <- t.came + n;
      Cstruct.to_string into ~len:n
    end
  in
  t.ahead <- Cstruct.empty;
  text

let close t = Option.iter Poller.forget t.direct; Eio.Resource.close t.socket

(* Eio copies in pieces of 4 KB, and TLS sends each answer that way. Most have less than that, and the others go in few pieces. *)
let small = 4 * 1024
let large = 64 * 1024

module Counted = struct
  type nonrec t = t

  let read_methods = []

  let single_read t into =
    if Cstruct.is_empty t.ahead then begin
      let n = receive t into in
      t.came <- t.came + n;
      n
    end
    else begin
      let n = min (Cstruct.length t.ahead) (Cstruct.length into) in
      Cstruct.blit t.ahead 0 into 0 n;
      t.ahead <- Cstruct.shift t.ahead n;
      n
    end

  (* one that fails stays among those that are being sent: the socket takes nothing any more *)
  let single_write t what =
    t.sending <- t.sending + 1;
    let n = match t.direct with Some socket -> Poller.write socket what | None -> Eio.Flow.single_write t.socket what in
    t.sending <- t.sending - 1;
    t.taken <- t.taken + n;
    n

  let rec send t what = if not (Cstruct.is_empty what) then send t (Cstruct.shift what (single_write t [ what ]))

  let copy t ~src =
    let rec from piece =
      match Eio.Flow.single_read src piece with
      | exception End_of_file -> ()
      | n ->
        send t (Cstruct.sub piece 0 n);
        from (if n = small && Cstruct.length piece = small then Cstruct.create large else piece)
    in
    from (Cstruct.create small)

  let shutdown t what = Eio.Flow.shutdown t.socket what
end

let as_flow : (t, [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ]) Eio.Resource.handler =
  Eio.Resource.handler (H (Eio.Resource.Close, close) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Counted)))

let flow t = Eio.Resource.T (t, as_flow)

let write t buffer ~len text =
  match t.direct with
  | Some socket -> Poller.write_text socket buffer ~len text
  | None -> Counted.send t (Cstruct.append (Cstruct.of_bytes buffer ~len) (Cstruct.of_string text))

(* seconds: for all of it, and while nothing comes *)
let farewell = 5.
let silence = 1.

let linger t flow ~clock ~(patience : Patience.t) =
  let nowhere = Cstruct.create large in
  let next () = Eio.Time.with_timeout_exn clock (min silence patience.seconds) (fun () -> Counted.single_read t nowhere) in
  let take () =
    Eio.Flow.shutdown flow `Send; (* with TLS this says only that no more comes *)
    (try Eio.Flow.shutdown t.socket `Send with Eio.Io _ -> ());
    while next () > 0 do () done
  in
  try Eio.Time.with_timeout_exn clock farewell take with End_of_file | Eio.Time.Timeout | Eio.Io _ -> ()

let pass_over t n = t.ahead <- Cstruct.shift t.ahead n

let rec beginning t ~whole =
  let so_far = Cstruct.to_string t.ahead in
  if whole so_far then so_far
  else begin
    let more = Cstruct.create small in
    let n = receive t more in
    t.came <- t.came + n;
    t.ahead <- Cstruct.append t.ahead (Cstruct.sub more 0 n);
    beginning t ~whole
  end

(* where there is no poller, or nothing that it could watch *)
let look_after t ~sw ~(patience : Patience.t) =
  let rec look before =
    Eio.Time.Timeout.sleep patience.timeout;
    Eio.Time.Timeout.sleep patience.timeout;
    let now = if t.sending > 0 then Some t.taken else None in
    if Option.is_some now && now = before then Eio.Switch.fail sw Gone else look now
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> look None; `Stop_daemon)

let with_ ~(patience : Patience.t) socket f =
  let make direct = { socket = (socket :> socket); direct; ahead = Cstruct.empty; came = 0; taken = 0; sending = 0 } in
  match (Poller.current (), Eio_unix.Resource.fd_opt socket) with
  | Some poller, Some fd ->
    let watched = Eio_unix.Fd.use_exn "watch" fd (Poller.watch poller) in
    Poller.give_up watched ~after:(2. *. patience.seconds) Gone;
    (* it ends when nothing is to follow *)
    let rec until_over step =
      match step () with
      | Poller.Over -> Poller.forget watched; Poller.Over
      | Rest rest -> Rest { rest with next = (fun ~ready -> until_over (fun () -> rest.next ~ready)) }
      | exception Gone -> Poller.forget watched; Over
      | exception e -> let trace = Printexc.get_raw_backtrace () in Poller.forget watched; Printexc.raise_with_backtrace e trace
    in
    until_over (fun () -> f (make (Some watched)))
  | _ -> (
    match Eio.Switch.run (fun sw -> let t = make None in look_after t ~sw ~patience; f t) with step -> step | exception Gone -> Over)

let%test_unit "what comes is counted, and one that is sent nothing may be silent" =
  let ended =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun outer ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw:outer () in
    let came_ = ref 0 in
    let _ : Poller.step =
      with_ ~patience:(Patience.seconds (Eio.Stdenv.mono_clock env) 0.001) ours @@ fun peer ->
      let into = Cstruct.create 10 in
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.01;
      Eio.Flow.copy_string "hello" theirs;
      Hunt_unit.check "heard" (Eio.Flow.single_read (flow peer) into = 5 && Cstruct.to_string ~len:5 into = "hello");
      came_ := came peer;
      Poller.Over
    in
    !came_
  in
  Hunt_unit.check_eq "bytes" ~expected:"5" ~got:(string_of_int ended)

let%test_unit "one can look at how it begins, and nothing of that is lost" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
  ignore @@ with_ ~patience:(Patience.seconds (Eio.Stdenv.mono_clock env) 5.) ours @@ fun peer ->
  let say () = Eio.Flow.copy_string "hel" theirs; Eio.Fiber.yield (); Eio.Flow.copy_string "lo you" theirs; Eio.Flow.shutdown theirs `Send in
  let look () =
    let first = beginning peer ~whole:(fun text -> String.length text >= 5) in
    Hunt_unit.check "enough of it" (String.length first >= 5 && String.starts_with ~prefix:first "hello you");
    Hunt_unit.check "the same once more" (beginning peer ~whole:(fun _ -> true) = first);
    let into = Cstruct.create 2 in
    Hunt_unit.check "and then all of it is read" (Eio.Flow.single_read (flow peer) into = 2 && Cstruct.to_string into ^ Eio.Flow.read_all (flow peer) = "hello you");
    Hunt_unit.check_eq "counted once" ~expected:"9" ~got:(string_of_int (came peer))
  in
  Eio.Fiber.both say look;
  Poller.Over

let direct t = t.direct
let patience t (patience : Patience.t) =
  match t.direct with Some socket -> { patience with run = (fun f -> Poller.patiently socket ~seconds:patience.seconds f) } | None -> patience
