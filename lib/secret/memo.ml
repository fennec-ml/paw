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

let%test "it is worked out once, whoever asks" =
  let times = Atomic.make 0 in
  let get = make (fun () -> Atomic.incr times; Domain.cpu_relax (); ref 1) in
  let all = List.map Domain.join (List.init 3 (fun _ -> Domain.spawn get)) in
  Atomic.get times = 1 && List.for_all (fun one -> one == get ()) all

let%test "what failed is tried again" =
  let times = ref 0 in
  let get = make (fun () -> incr times; if !times = 1 then failwith "not yet" else !times) in
  (match get () with _ -> false | exception Failure _ -> true) && get () = 2 && get () = 2
