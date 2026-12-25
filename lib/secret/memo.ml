(* [lazy] raises when two domains want it at once. *)

let make f =
  let mutex = Mutex.create () and known = Atomic.make None in
  fun () ->
    match Atomic.get known with
    | Some value -> value
    | None ->
      Mutex.protect mutex (fun () ->
          match Atomic.get known with
          | Some value -> value
          | None -> let value = f () in Atomic.set known (Some value); value)
