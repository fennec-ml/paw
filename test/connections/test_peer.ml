(* Peer. *)
open Peer

(* so many bytes are sent to one that takes at most [most] of them every [seconds] *)
let sending ?(size = 100_000) ~seconds ~most () =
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

let%test "one that takes a little now and then gets all of it, however long that is" = sending ~seconds:50. ~most:1_000 () = `Has_all_after 5_100.
let%test "one that takes nothing any more is gone after two minutes" = sending ~seconds:1e9 ~most:1_000 () = `Gone_after 120.
let%test "what is large goes in large pieces, for TLS sends all at once" = sending ~seconds:1. ~most:max_int () = `Has_all_after 3.
