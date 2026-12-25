(* Graceful shutdown for {!Server.run}: what "stop" means for a server that keeps connections open.

   Eio's [run_server ~stop] stops accepting and then waits for EVERY existing connection to finish. A
   browser holds idle keep-alive connections and long-lived websockets (livereload, DDP) that never
   finish on their own, so that wait was unbounded: one idle tab held a SIGTERM until the client gave
   up (a dev restart ended in the supervisor's SIGKILL, a deploy in the orchestrator's). The right
   shutdown — Go's [Server.Shutdown], nginx's [quit] — is: stop accepting, let requests that are
   being ANSWERED finish, and close everything else (idle connections, websockets: their clients
   reconnect to the next process).

   So the server counts the requests in flight. The count is the only per-request cost, and it is
   uncontended: one cache-line-padded counter per domain slot, written only by the domain that owns
   the slot, summed only while shutting down.

   A connection accepted but whose first request is not read yet is not idle: its client connected
   to send one (on loopback the bytes follow the connect by microseconds), and closing it answers that
   request with nothing — measured, an empty reply during a dev restart. So a FRESH connection is
   counted too (once per connection, not per request), and shutdown waits for it — but only
   [first_request_grace]: a browser's speculative preconnect may never send a byte, and must not hold
   a restart. *)

type t = {
  in_flight : int Atomic.t array; (* per-domain-slot counts of requests being answered *)
  fresh : int Atomic.t array; (* per-domain-slot counts of connections whose first request is unread *)
  stopping : bool Atomic.t;
  stop : unit Eio.Promise.t; (* resolved when shutdown begins: stop accepting *)
  resolve_stop : unit Eio.Promise.u;
}

(* a power of two, so a domain's slot is a mask; two domains sharing a slot stay correct (atomics) *)
let slots = 64

let create () =
  let stop, resolve_stop = Eio.Promise.create () in
  { in_flight = Array.init slots (fun _ -> Atomic.make_contended 0); fresh = Array.init slots (fun _ -> Atomic.make_contended 0); stopping = Atomic.make false; stop; resolve_stop }

let slot counts = counts.((Domain.self () :> int) land (slots - 1))
let enter t = Atomic.incr (slot t.in_flight)
let leave t = Atomic.decr (slot t.in_flight)
let arrive t = Atomic.incr (slot t.fresh)
let depart t = Atomic.decr (slot t.fresh)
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
