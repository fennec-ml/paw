(* Acceptor. *)
open Acceptor

(* a listening socket that fails as often as it is told to, and then has one connection after the other *)
module Fake = struct
  type tag = [ `Generic | `Unix ]
  type t = { mutable failures : exn list; mutable taken : int }

  let accept t ~sw =
    match t.failures with
    | e :: rest -> t.failures <- rest; raise e
    | [] ->
      t.taken <- t.taken + 1;
      let ours, _ = Eio_unix.Net.socketpair_stream ~sw () in
      Eio.Fiber.yield ();
      ((ours :> tag Eio.Net.stream_socket_ty Eio.Resource.t), `Unix "")

  let close _ = ()
  let listening_addr _ = `Unix ""

  (* from Eio 1.4 on a socket has these as well *)
  let setsockopt _ _ _ = ()
  let getsockopt _ _ = invalid_arg "a fake has no options"
end [@@warning "-32"]

(* what it had to tell of *)
let troubles_ ?(failures = []) ~places handle test =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and fake = { Fake.failures; taken = 0 } and stop, tell_stop = Eio.Promise.create () and troubles = ref [] in
  let on_trouble e = troubles := e :: !troubles in
  let serve () =
    run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:1 ~tick:1. ~clock ~places:(Eio.Semaphore.make places) ~stop ~on_error:raise ~on_trouble
      [ (Eio.Resource.T (fake, Eio.Net.Pi.listening_socket (module Fake)), fun _ _ -> handle (); Poller.Over) ]
  in
  Eio.Time.with_timeout_exn clock 5. (fun () -> Eio.Fiber.both serve (fun () -> test ~clock fake; Eio.Promise.resolve tell_stop ()));
  !troubles

let%test "when no more files can be open it is said once, and it goes on as soon as it can [budget 500ms: tries three times]" =
  let full = Eio.Exn.create (Eio.Exn.X (Eio_unix.Unix_error (Unix.EMFILE, "accept", ""))) and come = ref 0 in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles_ ~failures:[ full; full ] ~places:1 (fun () -> incr come) until_one_has_come = [ full ]

let%test "one that has left before its turn holds nobody up" =
  let left code = Eio_unix.Unix_error (code, "accept", "") and come = ref 0 in
  let failures = List.concat (List.init 50 (fun _ -> [ Eio.Net.err (Connection_reset (left ECONNRESET)); Eio.Exn.create (Eio.Exn.X (left ECONNABORTED)) ])) in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles_ ~failures ~places:1 (fun () -> incr come) until_one_has_come = []

let%test_unit "so many are taken as there are places, and the next one when one of them is free" =
  let go, let_go = Eio.Promise.create () and come = ref 0 in
  let test ~clock (fake : Fake.t) =
    let wait_for n = while !come < n do Eio.Time.sleep clock 0.001 done in
    wait_for 2;
    for _ = 1 to 20 do Eio.Fiber.yield () done;
    Hunt_unit.check "the third one waits, and the fourth is not even accepted" (!come = 2 && fake.taken = 3);
    Eio.Promise.resolve let_go ();
    wait_for 3
  in
  ignore (troubles_ ~places:2 (fun () -> incr come; Eio.Promise.await go) test)

let%test_unit "a connection goes to the domain that has the fewest, ready for use, and all of them end before it returns" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  Eio.Time.with_timeout_exn clock 10. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let door = Eio.Net.listen ~sw ~backlog:20 net (`Tcp (Support.loopback, 0)) and stop, tell_stop = Eio.Promise.create () in
  let count = Array.init 64 (fun _ -> Atomic.make 0) and right = Atomic.make 0 and over = Atomic.make 0 in
  let handle flow address =
    let on_the_socket f = Eio_unix.Fd.use_exn "test" (Option.get (Eio_unix.Resource.fd_opt flow)) f in
    let leaves_at_once = on_the_socket (fun fd -> Unix.getsockopt fd TCP_NODELAY) in
    if leaves_at_once && (match address with `Tcp (ip, port) -> ip = Support.loopback && port > 0 | `Unix _ -> false) then Atomic.incr right;
    Atomic.incr count.((Domain.self () :> int) mod 64);
    ignore (Eio.Flow.read_all flow);
    Atomic.incr over;
    Poller.Over
  in
  let serve () =
    run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:3 ~tick:1. ~clock ~places:(Eio.Semaphore.make 100) ~stop ~on_error:raise ~on_trouble:raise [ (door, handle) ]
  in
  let test () =
    let clients = List.init 12 (fun _ -> Eio.Net.connect ~sw net (Eio.Net.listening_addr door)) in
    while Atomic.get right < 12 do Eio.Time.sleep clock 0.001 done;
    Hunt_unit.check "each has about as many" (* two may choose at the same moment *) (match List.filter (( <> ) 0) (Array.to_list (Array.map Atomic.get count)) with [ _; _; _ ] as each -> List.for_all (fun n -> n >= 3) each | _ -> false);
    Eio.Promise.resolve tell_stop ();
    Eio.Time.sleep clock 0.01;
    List.iter Eio.Flow.close clients
  in
  Eio.Fiber.both serve test;
  Hunt_unit.check "none is left" (Atomic.get over = 12)
