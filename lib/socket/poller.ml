(* See the interface. A socket is told of once for each change, so it has to be remembered here what it was: readable until a read finds
   nothing more, writable until a write is not taken as a whole. *)

type fd = Unix.file_descr

external create : unit -> int = "paw_poller_create"
external add : int -> fd -> int = "paw_poller_add" [@@noalloc]
external await_writable : int -> fd -> int = "paw_poller_await_writable" [@@noalloc]
external once : int -> fd -> int = "paw_poller_once" [@@noalloc]
external accept_at_once : fd -> Bytes.t -> int = "paw_accept" [@@noalloc]
external remove : int -> fd -> int = "paw_poller_remove" [@@noalloc]
external changes : int -> int array -> int = "paw_poller_changes" [@@noalloc]
external receive : fd -> Cstruct.buffer -> int -> int -> int = "paw_receive" [@@noalloc]
external send : fd -> Cstruct.t list -> int = "paw_send" [@@noalloc]
external send_text : fd -> Bytes.t -> int -> string -> int -> int = "paw_send_text" [@@noalloc]
external fail : int -> string -> 'a = "paw_socket_failed"
external codes : unit -> int * int * int = "paw_socket_codes"

(* a file of Unix is its number *)
external number : fd -> int = "%identity"
external file : int -> fd = "%identity"

let would_block, broken_pipe, reset = codes ()
let at_once = 256
let readable = 1
let writable = 2
let ended = 4

(* One direction of a socket. Whoever waits there waits for some ticks at most. They are counted only meanwhile, so no clock is needed, and
   a domain that was busy with something else takes nothing off the time of its clients. *)
type way = { mutable is_open : bool; mutable waiter : (unit, exn) result Eio.Promise.u option; mutable waited : int; mutable at_most : int }

type t = {
  set : int;
  sockets : (int, socket) Hashtbl.t;
  doors : (int, unit Eio.Promise.u) Hashtbl.t; (* where somebody waits for a connection *)
  tick : float;
  arrived : Eio.Condition.t; (* after there was no socket at all *)
}

and socket = {
  poller : t;
  fd : fd;
  reading : way;
  writing : way;
  mutable resting : (ready:bool -> unit) option; (* nobody waits, and this is called instead *)
  mutable has_ended : bool; (* nothing changes any more, so it stays readable *)
  mutable is_forgotten : bool;
  mutable turns : int;
  mutable gone : exn;
  mutable is_gone : bool;
}

let way () = { is_open = true; waiter = None; waited = 0; at_most = max_int }

let wake way result = match way.waiter with None -> () | Some waiter -> way.waiter <- None; Eio.Promise.resolve waiter result

let wake_reading socket ~ready =
  match socket.resting with
  | Some go_on ->
    socket.resting <- None;
    socket.reading.at_most <- max_int; (* what comes now may wait as long as it likes *)
    go_on ~ready
  | None -> wake socket.reading (if ready then Ok () else Error Eio.Time.Timeout)

(* how much has changed *)
let look t out =
  let n = changes t.set out in
  if n < 0 then fail (-n) "poller";
  for i = 0 to n - 1 do
    match Hashtbl.find_opt t.sockets out.(2 * i) with
    | None -> Option.iter (fun waiter -> Hashtbl.remove t.doors out.(2 * i); Eio.Promise.resolve waiter ()) (Hashtbl.find_opt t.doors out.(2 * i))
    | Some socket ->
      let is = out.((2 * i) + 1) in
      if is land ended <> 0 then socket.has_ended <- true;
      if is land writable <> 0 then begin socket.writing.is_open <- true; wake socket.writing (Ok ()) end;
      if is land readable <> 0 then begin socket.reading.is_open <- true; wake_reading socket ~ready:true end
  done;
  n

(* Each time that Eio looks whether something has happened costs as much as a request. Under load there is something new as soon as this is
   through with what there was, so it goes on by itself for a while. Then all others have their turn. *)
let rounds = 16

(* A client that asks for one thing after the other has its next request here a few microseconds after an answer, and to sleep and be woken
   takes longer than that: with one or two clients this doubles what they get. So before it sleeps this goes on looking for a moment. Where
   that was in vain it is not done the next time, then not the next three times, and so on: most clients are far away, and nobody is to pay
   for them. *)
(* nanoseconds. For the first few nobody else is asked, since that costs a call of the system, too. *)
let first_moment = 5_000L
let moment = 20_000L
let longest_pause = 255

type patience = { mutable pause : int; mutable paused : int }

let rec comes_before t out until =
  look t out > 0 || look t out > 0 || look t out > 0 || look t out > 0 || (Int64.compare (Mtime_clock.now_ns ()) until < 0 && comes_before t out until)

let comes_soon t out p =
  if p.paused < p.pause then begin p.paused <- p.paused + 1; false end
  else begin
    let looks_for ns = comes_before t out (Int64.add (Mtime_clock.now_ns ()) ns) in
    let comes = looks_for first_moment || (Eio.Fiber.yield (); looks_for moment) in
    p.paused <- 0;
    p.pause <- (if comes then 0 else min longest_pause ((2 * p.pause) + 1));
    comes
  end

let rec serve t out p left =
  if left > 0 && (look t out > 0 || comes_soon t out p) then serve t out p (left - 1)
  else begin
    Eio_unix.await_readable (file t.set);
    serve t out p rounds
  end

let rec sweep t =
  if Hashtbl.length t.sockets = 0 then Eio.Condition.await_no_mutex t.arrived
  else begin
    Eio_unix.sleep t.tick;
    let late way ~waits = waits && (way.waited <- way.waited + 1; way.waited > way.at_most) in
    let late_readers = ref [] in
    let look _ socket =
      if late socket.reading ~waits:(Option.is_some socket.reading.waiter || Option.is_some socket.resting) then late_readers := socket :: !late_readers;
      if late socket.writing ~waits:(Option.is_some socket.writing.waiter) then begin
        socket.is_gone <- true;
        wake socket.writing (Error socket.gone)
      end
    in
    Hashtbl.iter look t.sockets;
    (* what these do may change the table *)
    List.iter (wake_reading ~ready:false) !late_readers
  end;
  sweep t

let mine : t option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)
let current () = Domain.DLS.get mine

let run ~tick f =
  let t = { set = create (); sockets = Hashtbl.create 64; doors = Hashtbl.create 4; tick; arrived = Eio.Condition.create () } in
  let before = current () in
  Domain.DLS.set mine (Some t);
  Fun.protect ~finally:(fun () -> Domain.DLS.set mine before; Unix.close (file t.set)) @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork_daemon ~sw (fun () -> serve t (Array.make (2 * at_once) 0) { pause = 0; paused = 0 } rounds);
  Eio.Fiber.fork_daemon ~sw (fun () -> sweep t);
  f ()

let watch poller fd =
  let socket = { poller; fd; reading = way (); writing = way (); resting = None; has_ended = false; is_forgotten = false; turns = 0; gone = End_of_file; is_gone = false } in
  let result = add poller.set fd in
  if result < 0 then fail (-result) "poller";
  Hashtbl.replace poller.sockets (number fd) socket;
  if Hashtbl.length poller.sockets = 1 then Eio.Condition.broadcast poller.arrived;
  socket

let forget socket =
  if not socket.is_forgotten then begin
    socket.is_forgotten <- true;
    socket.resting <- None;
    ignore (remove socket.poller.set socket.fd);
    Hashtbl.remove socket.poller.sockets (number socket.fd)
  end

(* its number may be that of another one by now *)
let check socket = if socket.is_forgotten then invalid_arg "this connection is closed"

let wait socket way =
  socket.turns <- 0;
  let woken, waiter = Eio.Promise.create () in
  way.waiter <- Some waiter;
  match Eio.Promise.await_exn woken with () -> () | exception e -> way.waiter <- None; raise e

(* A socket on which there is always something to do would let nobody else have a turn. *)
let turns = 64
let take_turn socket = socket.turns <- socket.turns + 1; if socket.turns > turns then begin socket.turns <- 0; Eio.Fiber.yield () end

let failed code what =
  match fail (-code) what with
  | exception Unix.Unix_error (code, name, arg) -> (
    let e = Eio_unix.Unix_error (code, name, arg) in
    match code with ECONNRESET | EPIPE -> raise (Eio.Net.err (Connection_reset e)) | _ -> raise (Eio.Exn.create (Eio.Exn.X e)))
  | _ -> assert false

let rec read socket (into : Cstruct.t) =
  check socket;
  if not socket.reading.is_open then wait socket socket.reading;
  (* before it, and not after it: whoever reads can rely on it that nothing happens before the bytes are his *)
  take_turn socket;
  let n = receive socket.fd into.buffer into.off into.len in
  if n > 0 then begin
    (* less than there was room for, so there is no more, unless its end has come already, of which nothing is told again *)
    if n < into.len && not socket.has_ended then socket.reading.is_open <- false;
    n
  end
  else if n = 0 then raise End_of_file
  else if n = would_block then begin socket.reading.is_open <- false; read socket into end
  else failed n "read"

(* [send] says how much was taken *)
let rec write_with socket send =
  check socket;
  if socket.is_gone then raise socket.gone;
  if not socket.writing.is_open then begin
    socket.writing.waited <- 0;
    wait socket socket.writing
  end;
  let n = send socket.fd in
  if n >= 0 then begin take_turn socket; n end
  else if n = would_block then begin
    socket.writing.is_open <- false;
    ignore (await_writable socket.poller.set socket.fd);
    write_with socket send
  end
  else begin
    socket.is_gone <- true;
    if n = broken_pipe || n = reset then raise socket.gone else failed n "write"
  end

let write socket pieces = write_with socket (fun fd -> send fd pieces)

let write_text socket buffer ~len text =
  let rec from sent = if sent < len + String.length text then from (sent + write_with socket (fun fd -> send_text fd buffer len text sent)) in
  from 0

let ticks t seconds = let n = seconds /. t.tick in if n < 1e9 then int_of_float (ceil n) else max_int

let failure_of code what = match failed code what with exception e -> e | _ -> assert false

let address from : Eio.Net.Sockaddr.stream =
  let port = Bytes.get_uint16_be from 1 and ip size = Eio.Net.Ipaddr.of_raw (Bytes.sub_string from 3 size) in
  match Bytes.get_uint8 from 0 with 4 -> `Tcp (ip 4, port) | 6 -> `Tcp (ip 16, port) | _ -> `Unix ""

let rec accept t door =
  let from = Bytes.create 19 in
  let n = accept_at_once door from in
  if n >= 0 then (file n, address from)
  else if n <> would_block then raise (failure_of n "accept")
  else begin
    let somebody, waiter = Eio.Promise.create () in
    let result = once t.set door in
    if result < 0 then raise (failure_of result "poller");
    Hashtbl.replace t.doors (number door) waiter;
    match Eio.Promise.await somebody with
    | () -> accept t door
    | exception e -> Hashtbl.remove t.doors (number door); ignore (remove t.set door); raise e
  end

let patiently socket ~seconds f =
  let way = socket.reading in
  way.waited <- 0;
  way.at_most <- ticks socket.poller seconds;
  match f () with
  | result -> way.at_most <- max_int; result
  | exception e -> way.at_most <- max_int; raise e

let give_up socket ~after gone = socket.writing.at_most <- ticks socket.poller after; socket.gone <- gone

type step = Over | Rest of { socket : socket; seconds : float; next : ready:bool -> step }

let is_quiet socket = not socket.reading.is_open

let rest ~sw socket ~seconds go_on =
  let go_on ~ready = if Eio.Switch.get_error sw = None then Eio.Fiber.fork ~sw (fun () -> go_on ~ready) in
  if socket.reading.is_open then go_on ~ready:true
  else begin
    socket.turns <- 0;
    socket.reading.waited <- 0;
    socket.reading.at_most <- ticks socket.poller seconds;
    socket.resting <- Some go_on
  end
