(* The other side of one connection. All that goes there and comes from there passes here, below TLS, so that it can be seen whether
   it goes on. What counts is that, and not how long it takes: a phone with a bad connection may take an hour for a large file. But one
   that takes nothing at all would hold its place in the server, and all that its answer is made from, for as long as it likes. *)

exception Gone

type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type t = {
  socket : socket;
  mutable ahead : Cstruct.t; (* what has been looked at, and is still to be read *)
  mutable came : int;
  mutable taken : int;
  mutable sending : int;
}

let came t = t.came

(* Eio copies in pieces of 4 KB, and TLS sends each answer that way. Most have less than that, and the others go in few pieces. *)
let small = 4 * 1024
let large = 64 * 1024

module Counted = struct
  type nonrec t = t

  let read_methods = []

  let single_read t into =
    if Cstruct.is_empty t.ahead then begin
      let n = Eio.Flow.single_read t.socket into in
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
    let n = Eio.Flow.single_write t.socket what in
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
  Eio.Resource.handler (H (Eio.Resource.Close, fun t -> Eio.Resource.close t.socket) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Counted)))

let flow t = Eio.Resource.T (t, as_flow)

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
    let n = Eio.Flow.single_read t.socket more in
    t.came <- t.came + n;
    t.ahead <- Cstruct.append t.ahead (Cstruct.sub more 0 n);
    beginning t ~whole
  end

let watched ~sw ~timeout socket =
  let t = { socket = (socket :> socket); ahead = Cstruct.empty; came = 0; taken = 0; sending = 0 } in
  let rec look before =
    Eio.Time.Timeout.sleep timeout;
    Eio.Time.Timeout.sleep timeout;
    let now = if t.sending > 0 then Some t.taken else None in
    if Option.is_some now && now = before then Eio.Switch.fail sw Gone else look now
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> look None; `Stop_daemon);
  t
