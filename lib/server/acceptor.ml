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

(* A connection stays with its domain. So it goes to the one that has the fewest, and none has to do the work of others while these do
   nothing. Each says how many it has, or that it takes no more. *)
type 'door domain = { open_ : int Atomic.t; given : ('door * Unix.file_descr * Eio.Net.Sockaddr.stream) Eio.Stream.t }

let domain _ = { open_ = Atomic.make_contended 0; given = Eio.Stream.create max_int }
let closed = -1

(* [false] if it takes no more *)
let rec count domain =
  let n = Atomic.get domain.open_ in
  n <> closed && (Atomic.compare_and_set domain.open_ n (n + 1) || count domain)

(* its own, if that has no more than any other *)
let least own all =
  let fewer best other = let n = Atomic.get other.open_ in if n <> closed && n < Atomic.get best.open_ then other else best in
  Array.fold_left fewer own all

let serve ~clock ~places ~stop ~on_error ~told ~on_trouble ~own ~all doors =
  Eio.Switch.run ~name:"connections" @@ fun sw ->
  let all_over = Eio.Condition.create () in
  (* one that waits for its next request has no fiber for which the switch would wait *)
  let connection flow addr first () =
    let over () =
      Eio.Flow.close flow;
      Eio.Semaphore.release places;
      if Atomic.fetch_and_add own.open_ (-1) = 1 then Eio.Condition.broadcast all_over
    in
    let rec go step =
      match step () with
      | Poller.Over -> over ()
      | Rest { socket; seconds; next } -> Poller.rest ~sw socket ~seconds (fun ~ready -> go (fun () -> next ~ready))
      | exception (Eio.Cancel.Cancelled _ as e) -> over (); raise e
      | exception e -> over (); on_error (Eio.Exn.add_context e "handling connection from %a" Eio.Net.Sockaddr.pp addr)
    in
    go first
  in
  let start handle flow addr = let addr = plain addr in Eio.Fiber.fork ~sw (connection flow addr (fun () -> handle flow addr)) in
  let start_at (_, handle) fd addr = start handle (Eio_unix.Net.import_socket_stream ~sw ~close_unix:true fd) addr in
  let trouble e =
    let now = Eio.Time.now clock and last = Atomic.get told in
    if now -. last > told_every && Atomic.compare_and_set told last now then on_trouble e;
    Eio.Time.sleep clock pause
  in
  (* While all places are taken nobody else is accepted: the others wait in the kernel's queue and hold no open file here. *)
  let next ((socket, handle) as door) =
    match (Poller.current (), Eio_unix.Resource.fd_opt socket) with
    | Some poller, Some listening ->
      let fd, addr = Eio_unix.Fd.use_exn "accept" listening (Poller.accept poller) in
      (match Eio.Semaphore.acquire places with () -> () | exception e -> Unix.close fd; raise e);
      let domain = least own all in
      if domain != own && count domain then Eio.Stream.add domain.given (door, fd, addr) else begin ignore (count own); start_at door fd addr end
    | _ ->
      let flow, addr = Eio.Net.accept ~sw socket in
      Eio.Semaphore.acquire places;
      ignore (count own);
      start handle flow addr
  in
  (* the poller asks without waiting *)
  if Poller.current () <> None then
    List.iter (fun (socket, _) -> Option.iter (fun fd -> Eio_unix.Fd.use_exn "accept" fd Unix.set_nonblock) (Eio_unix.Resource.fd_opt socket)) doors;
  let rec accept door () =
    (match next door with
     | () -> ()
     | exception (Eio.Cancel.Cancelled _ as e) -> raise e
     | exception e -> if not (has_left e) then trouble e);
    accept door ()
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do let door, fd, addr = Eio.Stream.take own.given in start_at door fd addr done; `Stop_daemon);
  Eio.Fiber.first (fun () -> Eio.Fiber.all (List.map accept doors)) (fun () -> Eio.Promise.await stop);
  while not (Atomic.compare_and_set own.open_ 0 closed) do Eio.Condition.await_no_mutex all_over done

let run ~domain_mgr ~domains ~tick ~clock ~places ~stop ~on_error ~on_trouble doors =
  let told = Atomic.make neg_infinity and all = Array.init domains domain in
  let serve own () =
    Minor_heap.enlarge ();
    Client_pool.run @@ fun () ->
    Poller.run ~tick @@ fun () -> serve ~clock ~places ~stop ~on_error ~told ~on_trouble ~own ~all doors
  in
  Eio.Switch.run @@ fun sw ->
  for i = 1 to domains - 1 do Eio.Fiber.fork ~sw (fun () -> Eio.Domain_manager.run domain_mgr (serve all.(i))) done;
  serve all.(0) ()

let%test_unit "a connection goes to the domain that has the fewest, ready for use, and all of them end before it returns" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  Eio.Time.with_timeout_exn clock 10. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let door = Eio.Net.listen ~sw ~backlog:20 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) and stop, tell_stop = Eio.Promise.create () in
  let count = Array.init 64 (fun _ -> Atomic.make 0) and right = Atomic.make 0 and over = Atomic.make 0 in
  let handle flow address =
    let on_the_socket f = Eio_unix.Fd.use_exn "test" (Option.get (Eio_unix.Resource.fd_opt flow)) f in
    let leaves_at_once = on_the_socket (fun fd -> Unix.getsockopt fd TCP_NODELAY) in
    if leaves_at_once && (match address with `Tcp (ip, port) -> ip = Eio.Net.Ipaddr.V4.loopback && port > 0 | `Unix _ -> false) then Atomic.incr right;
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

(* what it had to tell of *)
let%fixture troubles ?(failures = []) ~places handle test =
  (* a listening socket that fails as often as it is told to, and then has one connection after the other *)
  let module Fake = struct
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
  end [@warning "-32"] in
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and fake = { Fake.failures; taken = 0 } and stop, tell_stop = Eio.Promise.create () and told = ref [] in
  let on_trouble e = told := e :: !told in
  let serve () =
    run ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~domains:1 ~tick:1. ~clock ~places:(Eio.Semaphore.make places) ~stop ~on_error:raise ~on_trouble
      [ (Eio.Resource.T (fake, Eio.Net.Pi.listening_socket (module Fake)), fun _ _ -> handle (); Poller.Over) ]
  in
  Eio.Time.with_timeout_exn clock 5. (fun () -> Eio.Fiber.both serve (fun () -> test ~clock (fun () -> fake.taken); Eio.Promise.resolve tell_stop ()));
  !told

let%test "when no more files can be open it is said once, and it goes on as soon as it can [budget 500ms: tries three times]" =
  let full = Eio.Exn.create (Eio.Exn.X (Eio_unix.Unix_error (Unix.EMFILE, "accept", ""))) and come = ref 0 in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles ~failures:[ full; full ] ~places:1 (fun () -> incr come) until_one_has_come = [ full ]

let%test "one that has left before its turn holds nobody up" =
  let left code = Eio_unix.Unix_error (code, "accept", "") and come = ref 0 in
  let failures = List.concat (List.init 50 (fun _ -> [ Eio.Net.err (Connection_reset (left ECONNRESET)); Eio.Exn.create (Eio.Exn.X (left ECONNABORTED)) ])) in
  let until_one_has_come ~clock _ = while !come = 0 do Eio.Time.sleep clock 0.002 done in
  troubles ~failures ~places:1 (fun () -> incr come) until_one_has_come = []

let%test_unit "so many are taken as there are places, and the next one when one of them is free" =
  let go, let_go = Eio.Promise.create () and come = ref 0 in
  let test ~clock taken =
    let wait_for n = while !come < n do Eio.Time.sleep clock 0.001 done in
    wait_for 2;
    for _ = 1 to 20 do Eio.Fiber.yield () done;
    Hunt_unit.check "the third one waits, and the fourth is not even accepted" (!come = 2 && taken () = 3);
    Eio.Promise.resolve let_go ();
    wait_for 3
  in
  ignore (troubles ~places:2 (fun () -> incr come; Eio.Promise.await go) test)
