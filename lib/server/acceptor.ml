(* Takes the connections from listening sockets, each in a fiber of its own. *)

(* when none can be accepted: so long until it is tried again, and until that is told once more *)
let pause = 0.1
let told_every = 60.

(* it did not wait until its turn came *)
let has_left = function
  | Eio.Io ((Eio.Net.E (Connection_reset _) | Eio.Exn.X (Eio_unix.Unix_error (Unix.ECONNABORTED, _, _))), _) -> true
  | _ -> false

(* a socket for both families has 203.0.113.7 as ::ffff:203.0.113.7 *)
let plain = function `Tcp (address, port) -> `Tcp (Ip.plain address, port) | `Unix _ as other -> other

let serve ~clock ~places ~stop ~on_error ~told ~on_trouble doors =
  Eio.Switch.run ~name:"connections" @@ fun sw ->
  let connection handle flow addr () =
    Fun.protect ~finally:(fun () -> Eio.Flow.close flow; Eio.Semaphore.release places) @@ fun () ->
    match handle flow addr with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> on_error (Eio.Exn.add_context e "handling connection from %a" Eio.Net.Sockaddr.pp addr)
  in
  let trouble e =
    let now = Eio.Time.now clock and last = Atomic.get told in
    if now -. last > told_every && Atomic.compare_and_set told last now then on_trouble e;
    Eio.Time.sleep clock pause
  in
  let rec accept ((socket, handle) as door) () =
    (match Eio.Net.accept ~sw socket with
     | flow, addr ->
       (* While all places are taken nobody else is accepted: the others wait in the kernel's queue and hold no open file here. *)
       Eio.Semaphore.acquire places;
       Eio.Fiber.fork ~sw (connection handle flow (plain addr))
     | exception (Eio.Cancel.Cancelled _ as e) -> raise e
     | exception e -> if not (has_left e) then trouble e);
    accept door ()
  in
  Eio.Fiber.first (fun () -> Eio.Fiber.all (List.map accept doors)) (fun () -> Eio.Promise.await stop)

let run ~domain_mgr ~domains ~clock ~places ~stop ~on_error ~on_trouble doors =
  let told = Atomic.make neg_infinity in
  let serve () = Minor_heap.enlarge (); Client_pool.run @@ fun () -> serve ~clock ~places ~stop ~on_error ~told ~on_trouble doors in
  Eio.Switch.run @@ fun sw ->
  for _ = 2 to domains do Eio.Fiber.fork ~sw (fun () -> Eio.Domain_manager.run domain_mgr serve) done;
  serve ()
