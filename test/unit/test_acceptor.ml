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
    run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:1 ~clock ~places:(Eio.Semaphore.make places) ~stop ~on_error:raise ~on_trouble
      [ (Eio.Resource.T (fake, Eio.Net.Pi.listening_socket (module Fake)), fun _ _ -> handle ()) ]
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
