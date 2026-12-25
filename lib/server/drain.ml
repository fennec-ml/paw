(* How a server ends that keeps connections open. A browser holds some on which nothing is asked, and websockets, and neither ends by
   itself: whoever waited for all of them would wait for ever. So nobody new is let in, the requests that are being answered come to
   their end, and the rest is closed. A browser comes back to the next server.

   For that the requests have to be counted, which is the only thing here that each of them pays for. Each domain has a counter that
   nobody else writes to, and they are added up only at the end.

   A connection on which nothing was read yet has a client that is about to ask: closing it would answer that with nothing. So these are
   waited for, too, but not for long, since a browser may open one in advance and never use it. *)

type t = {
  in_flight : int Atomic.t array; (* requests being answered *)
  fresh : int Atomic.t array; (* connections whose first request is unread *)
  talking : int Atomic.t array; (* websockets *)
  stopping : bool Atomic.t;
  stop : unit Eio.Promise.t; (* resolved when shutdown begins: stop accepting *)
  resolve_stop : unit Eio.Promise.u;
  over : unit Eio.Promise.t; (* resolved when websockets are to end, too *)
  resolve_over : unit Eio.Promise.u;
}

(* a power of two, so a domain's slot is a mask; two domains sharing a slot stay correct (atomics) *)
let slots = 64

let create () =
  let stop, resolve_stop = Eio.Promise.create () and over, resolve_over = Eio.Promise.create () in
  let counts () = Array.init slots (fun _ -> Atomic.make_contended 0) in
  { in_flight = counts (); fresh = counts (); talking = counts (); stopping = Atomic.make false; stop; resolve_stop; over; resolve_over }

let slot counts = counts.((Domain.self () :> int) land (slots - 1))
let enter t = Atomic.incr (slot t.in_flight)
let leave t = Atomic.decr (slot t.in_flight)
let arrive t = Atomic.incr (slot t.fresh)
let depart t = Atomic.decr (slot t.fresh)
let over t = t.over
let sum counts = Array.fold_left (fun n a -> n + Atomic.get a) 0 counts
let in_flight t = sum t.in_flight
let fresh t = sum t.fresh
let stopping t = Atomic.get t.stopping
let stopped t = t.stop

(* idempotent: a second signal (Ctrl-C mashed) is the same request *)
let begin_stop t = if not (Atomic.exchange t.stopping true) then Eio.Promise.resolve t.resolve_stop ()

(* the poll step while waiting for in-flight requests: short, because a dev restart waits on it *)
let poll_interval = 0.002

(* how long shutdown waits for a fresh connection's first request: far beyond the loopback gap between
   a connect and its write, far below anything a restart would feel. Counted in polls, not read off the
   clock: on a loaded machine the process may stand still for all of it, and then neither it nor the
   client had a turn to send and read the request. *)
let first_request_polls = 25
let first_request_grace = float_of_int first_request_polls *. poll_interval

let quiet t ~clock ~grace =
  let deadline = Eio.Time.now clock +. grace in
  let rec wait polls =
    let busy = in_flight t > 0 || (polls < first_request_polls && fresh t > 0) in
    if busy && Eio.Time.now clock < deadline then (Eio.Time.sleep clock poll_interval; wait (polls + 1))
  in
  wait 0

let websocket t talk =
  let count = slot t.talking in
  Atomic.incr count;
  Fun.protect talk ~finally:(fun () -> Atomic.decr count)

(* on a good line it takes no time at all, and on a bad one nobody waits for that *)
let farewell = 0.25

let close_websockets t ~clock =
  ignore (Eio.Promise.try_resolve t.resolve_over ());
  let deadline = Eio.Time.now clock +. farewell in
  while sum t.talking > 0 && Eio.Time.now clock < deadline do Eio.Time.sleep clock poll_interval done
