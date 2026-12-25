(* Drain. *)
open Drain

let%test "a request entered and left is no longer in flight; stopping is idempotent" =
  let t = create () in
  enter t; enter t; leave t;
  let one = in_flight t = 1 in
  leave t;
  begin_stop t; begin_stop t;
  one && in_flight t = 0 && stopping t && Eio.Promise.is_resolved (stopped t)

let%test "quiet returns once the last in-flight request leaves, and never waits past the grace [budget 200ms: waits out a 20 ms leave and a 30 ms grace]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t = create () in
  enter t;
  let left = ref false and returned_after_leave = ref false in
  Eio.Fiber.both
    (fun () -> Eio.Time.sleep clock 0.02; left := true; leave t)
    (fun () -> quiet t ~clock ~grace:5.0; returned_after_leave := !left);
  enter t;
  let t1 = Eio.Time.now clock in
  quiet t ~clock ~grace:0.03;
  let bounded = Eio.Time.now clock -. t1 in
  (* still one in flight: quiet gave up at the grace, not before and not much after *)
  !returned_after_leave && in_flight t = 1 && bounded >= 0.025 && bounded < 1.0

let%test "a fresh connection holds quiet until its first request is read, but a silent one only for the first-request grace [budget 300ms: a 10 ms answer, a 50 ms silent preconnect]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t = create () in
  (* accepted; quiet starts before its request is read (a yield, not a sleep: a loaded machine's timer
     slack must not outrun the first-request grace), then it is answered 10 ms later *)
  arrive t;
  let answered = ref false and waited_for_it = ref false in
  Eio.Fiber.both
    (fun () -> Eio.Fiber.yield (); enter t; depart t; Eio.Time.sleep clock 0.01; answered := true; leave t)
    (fun () -> quiet t ~clock ~grace:5.0; waited_for_it := !answered);
  (* a preconnect that never sends: quiet gives up on it at the first-request grace, not the grace *)
  arrive t;
  let t1 = Eio.Time.now clock in
  quiet t ~clock ~grace:5.0;
  let took = Eio.Time.now clock -. t1 in
  !waited_for_it && fresh t = 1 && took >= first_request_grace -. 0.005 && took < 1.0
