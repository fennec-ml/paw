(* Peer. *)
open Peer

(* so many bytes are sent to one that takes at most [most] of them every [seconds] *)
let sending_ ?(size = 100_000) ~seconds ~most () =
  Fast_clock.run @@ fun ~timeout ~sleep ~now ->
  let module Slow = struct
    type t = unit
    let read_methods = []
    let single_read () _ = Eio.Fiber.await_cancel ()
    let single_write () what = sleep seconds; min most (Cstruct.lenv what)
    let copy () ~src:_ = ()
    let shutdown () _ = ()
  end in
  let socket = Eio.Resource.T ((), Eio.Resource.handler (H (Eio.Resource.Close, ignore) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Slow)))) in
  let patience = Patience.make (timeout 30.) ~seconds:30. ~now in
  let has_all = ref false in
  ignore (with_ ~patience socket (fun peer -> Eio.Flow.copy_string (String.make size 'x') (flow peer); has_all := true; Poller.Over));
  if !has_all then `Has_all_after (now ())
  else `Gone_after (now ())

let%test "one that takes a little now and then gets all of it, however long that is" = sending_ ~seconds:50. ~most:1_000 () = `Has_all_after 5_100.
let%test "one that takes nothing any more is gone after two minutes" = sending_ ~seconds:1e9 ~most:1_000 () = `Gone_after 120.
let%test "what is large goes in large pieces, for TLS sends all at once" = sending_ ~seconds:1. ~most:max_int () = `Has_all_after 3.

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
