(* What several of the tests need. *)

(* The environment belongs to the whole process, so each has it back as it was. One that is empty counts as none for Paw. *)
let with_env vars test =
  let before = List.map (fun (name, _) -> (name, Option.value (Sys.getenv_opt name) ~default:"")) vars in
  let set = List.iter (fun (name, value) -> Unix.putenv name value) in
  set vars;
  Fun.protect test ~finally:(fun () -> set before)

(* the browser's side of a compressed websocket, which keeps what came before *)
let inflater () =
  let t = Flate.stream (Zlib.create_inflate ~window_bits:(-15) ()) in
  fun payload -> Flate.run t (payload ^ Deflate.tail) No_flush

let contains hay needle =
  let n = String.length needle in
  let rec from i = i + n <= String.length hay && (String.sub hay i n = needle || from (i + 1)) in
  from 0

let loopback = Eio.Net.Ipaddr.V4.loopback

(* what answers for this endpoint, whatever its host *)
let dispatch ?(timeout = 5.) ?(request_timeout = 0.) ?(max_body = 8 * 1024 * 1024) ?(on_error = Request_error.as_text) ?on_access env endpoint : Dispatch.t =
  let endpoints = [ Dispatch.compile endpoint ] in
  { endpoints = (fun ~host:_ -> endpoints); max_body; clock = Eio.Stdenv.clock env; fs = Eio.Stdenv.fs env;
    patience = Patience.seconds (Eio.Stdenv.mono_clock env) timeout; request_timeout; on_error; on_access; secret_paths = Secret_paths.none; drain = Drain.create () }

(* one that is served without a poller, where nothing rests *)
let connection ?https ?proxied dispatch socket address = match Connection.serve dispatch ?https ?proxied socket address with Poller.Over -> () | Rest _ -> assert false

(* what comes back for these bytes over a real connection, up to its end *)
let exchange ~env dispatch request =
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let door = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (loopback, 0)) in
  let port = match Eio.Net.listening_addr door with `Tcp (_, port) -> port | `Unix _ -> 0 in
  Eio.Fiber.fork ~sw (fun () -> Eio.Net.accept_fork ~sw door ~on_error:raise (connection dispatch));
  let client = Eio.Net.connect ~sw net (`Tcp (loopback, port)) in
  Eio.Flow.copy_string request client;
  let answer = Eio.Buf_read.take_all (Eio.Buf_read.of_flow client ~max_size:20_000_000) in
  Eio.Flow.close client;
  answer
