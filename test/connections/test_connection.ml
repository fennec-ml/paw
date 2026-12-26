(* Connection, and Http1 in it. *)

(* The flagship proof: a self-signed cert terminates TLS in-process, and the very HTTPS client the
   ACME client uses round-trips a request whose handler sees [Conn.scheme = "https"]. Over a genuine
   TLS handshake on loopback — no openssl, no proxy — this locks BOTH that scheme=https propagates
   (so Secure cookies / force-https work over in-process HTTPS) AND that {!Tls_termination.self_signed}
   produces a server a real client can talk to. *)
let self_signed_ () = Tls_termination.self_signed ~hosts:[ "localhost" ] ()

let%test "in-process TLS: real handshake + the handler sees scheme=https [budget 300ms: a real TLS handshake over loopback]" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let cfg = self_signed_ () in
  (* an endpoint that simply echoes the request's scheme back as the body *)
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c (Conn.scheme c)) in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () -> Eio.Net.accept_fork ~sw sock ~on_error:ignore (Support.connection (Support.dispatch env ep) ~https:(Https.from (fun _ -> Some cfg))));
  (* an inline TLS client to the EXACT bound loopback address — deterministic (no DNS / IPv4-vs-IPv6
     ambiguity). The accept-all authenticator stands in for "trust the dev cert". *)
  let authenticator : X509.Authenticator.t = fun ?ip:_ ~host:_ _ -> Ok None in
  let cconf = match Paw_tls.Config.client ~authenticator () with Ok c -> c | Error (`Msg m) -> failwith m in
  let raw = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let tls = Paw_tls.Tls_eio.client_of_flow cconf raw in
  Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" tls;
  let response = Eio.Buf_read.take_all (Eio.Buf_read.of_flow tls ~max_size:65536) in
  (* status line "HTTP/1.1 200 OK" + the handler's scheme echo as the body *)
  Hunt_unit.contains response " 200 " && String.length response >= 5 && String.sub response (String.length response - 5) 5 = "https"

let%test_unit "one that begins no TLS, or something else, is let go" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and tls = self_signed_ () in
  let https = Https.from (fun _ -> Some tls) in
  let dispatch = Support.dispatch ~timeout:0.01 env (Endpoint.make ~name:"t" ()) in
  let says words =
    Eio.Switch.run @@ fun sw ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Flow.copy_string words theirs;
    let serve () = Support.connection dispatch ~https ours (`Unix "") in
    Eio.Time.with_timeout_exn clock 5. serve
  in
  says "";
  says "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

(* what comes back for it, and what the log has of it *)
let exchange_ ~env ~ep request =
  let accesses = ref [] in
  let answer = Support.exchange ~env (Support.dispatch env ep ~on_access:(fun a -> accesses := a :: !accesses)) request in
  (answer, !accesses)

let serve_one ~env ~ep request = fst (exchange_ ~env ~ep request)

(* a GET+POST endpoint, so the path exists for GET/HEAD/POST/OPTIONS but not DELETE *)
let getpost_ep () = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "home") |> Endpoint.post "/" (fun c -> Conn.text c "made")

let%test "wire: wrong method on an existing path → 405 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one ~env ~ep:(getpost_ep ()) "DELETE / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  Hunt_unit.contains resp " 405 " && Hunt_unit.contains (String.lowercase_ascii resp) "allow:" && Hunt_unit.contains resp "GET" && Hunt_unit.contains resp "POST" && Hunt_unit.contains resp "OPTIONS"

let%test "wire: OPTIONS with no explicit handler → automatic 204 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one ~env ~ep:(getpost_ep ()) "OPTIONS / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  Hunt_unit.contains resp " 204 " && Hunt_unit.contains (String.lowercase_ascii resp) "allow:"

let%test "wire: an unknown path is still a 404" =
  Eio_main.run @@ fun env ->
  let resp = serve_one ~env ~ep:(getpost_ep ()) "DELETE /nope HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  Hunt_unit.contains resp " 404 "

let access_of ~env ~ep request = match exchange_ ~env ~ep request with _, access :: _ -> Some access | _, [] -> None

(* an endpoint that answers a known, large-enough body so we can assert the post-finalize byte count *)
let body_ep body = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/p" (fun c -> Conn.text c body)

let%test_unit "on_access: method/path/status/bytes captured post-finalize" =
  Eio_main.run @@ fun env ->
  (* a small body (< the compress threshold) so post-finalize bytes == the body length exactly *)
  let body = "hello access" in
  match access_of ~env ~ep:(body_ep body) "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
  | None -> Hunt_unit.check "an access event was emitted" false
  | Some a ->
    Hunt_unit.check_eq "method" ~expected:"GET" ~got:a.Access.meth;
    Hunt_unit.check_eq "path" ~expected:"/p" ~got:a.Access.path;
    Hunt_unit.check "status 200" (a.Access.status = 200);
    Hunt_unit.check_eq "bytes = body length (uncompressed)" ~expected:(string_of_int (String.length body)) ~got:(string_of_int a.Access.bytes);
    Hunt_unit.check "dur_us is non-negative" (a.Access.dur_us >= 0);
    Hunt_unit.check "host carried" (a.Access.host = "localhost");
    Hunt_unit.check "no error on a 200" (a.Access.error = None)

let%test "on_access: a large body reports the POST-GZIP size (smaller than the source)" =
  Eio_main.run @@ fun env ->
  (* a highly compressible body well over the 1KB compress threshold → finalize gzips it; the event's
     bytes must reflect the compressed size, i.e. be much smaller than the source — the headline win
     (the old before_send logger could not see this number at all) *)
  let body = String.make 50_000 'a' in
  match access_of ~env ~ep:(body_ep body) "GET /p HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 200 && a.Access.bytes > 0 && a.Access.bytes < String.length body / 10

let%test "on_access: a throwing handler is logged as a 500 with the error message" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/boom" (fun _ -> failwith "kaboom") in
  match access_of ~env ~ep "GET /boom HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 500 && (match a.Access.error with Some m -> Hunt_unit.contains m "kaboom" | None -> false)

let%test_unit "of a stream the log has what went out, and why it was cut" =
  Eio_main.run @@ fun env ->
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/none" (fun c -> Conn.send_file c ~path:"/no/such/file" ())
    |> Endpoint.get "/uploads/:name" (fun c -> Conn.send_file c ~path:("/tmp/uploads/" ^ Conn.segment c "name") ())
    |> Endpoint.get "/rows" (fun c -> Conn.send_chunked c ~content_type:"text/csv" (fun emit -> emit "one,1\n"; emit "two,2\n"))
    |> Endpoint.get "/fails" (fun c -> Conn.send_chunked c ~content_type:"text/csv" (fun emit -> emit "one,1\n"; failwith "the second row"))
  in
  let get path = exchange_ ~env ~ep ("GET " ^ path ^ " HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n") in
  let has what path ~status ~bytes ~error =
    match get path with
    | answer, [ (a : Access.t) ] ->
      Hunt_unit.check what (a.status = status && Hunt_unit.contains answer (string_of_int status) && (bytes < 0 || a.bytes = bytes) && match (error, a.error) with None, None -> true | Some e, Some why -> Hunt_unit.contains why e | _ -> false)
    | _ -> Hunt_unit.check what false
  in
  has "a file that is not there" "/none" ~status:404 ~bytes:(-1) ~error:None;
  has "one out of its folder" "/uploads/..%2F..%2Fetc%2Fhosts" ~status:404 ~bytes:(-1) ~error:(Some {|does not send "/tmp/uploads/../../etc/hosts"|});
  has "all of it" "/rows" ~status:200 ~bytes:12 ~error:None;
  has "a part of it" "/fails" ~status:200 ~bytes:6 ~error:(Some "the second row")

(* drive a request through an endpoint that has [Logger.make ~sink:buf ()] mounted (the SAME shape
   as the 6 call sites: [Paw.use (Paw.Logger.make ())]) and NO server-level ~on_access. The logger
   paw installs a per-conn sink; the server's emit invokes it after finalize. This proves the back-
   compat wiring: a mounted logger still produces a line, now with the size + µs, with zero server
   wiring. *)
let%test_unit "back-compat: a mounted Logger paw logs (post-finalize) with no on_access" =
  Eio_main.run @@ fun env ->
  let buf = Buffer.create 128 in
  (* mount the logger exactly as userland does, forcing Logfmt + the test sink so the assertion is
     format-stable and capture-able *)
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.use (Logger.make ~format:Logger.Logfmt ~sink:(Buffer.add_string buf) ())
    |> Endpoint.get "/p" (fun c -> Conn.text c "hello logger")
  in
  ignore (Support.exchange ~env (Support.dispatch env ep) "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n");
  let out = Buffer.contents buf in
  Hunt_unit.check "the logger emitted a line" (String.length out > 0);
  Hunt_unit.check "line carries method=GET" (Hunt_unit.contains out "method=GET");
  Hunt_unit.check "line carries path=/p" (Hunt_unit.contains out "path=/p");
  Hunt_unit.check "line carries status=200" (Hunt_unit.contains out "status=200");
  Hunt_unit.check "line carries the byte count" (Hunt_unit.contains out (Printf.sprintf "bytes=%d" (String.length "hello logger")))

let asks ?(headers = "Connection: close\r\n") ?(body = "") request = Printf.sprintf "%s HTTP/1.1\r\nHost: x\r\n%s\r\n%s" request headers body
let sized body = Printf.sprintf "Content-Length: %d\r\n" (String.length body)
let count what text =
  let n = String.length what in
  let rec from i found = if i + n > String.length text then found else if String.sub text i n = what then from (i + n) (found + 1) else from (i + 1) found in
  from 0 0

let%test_unit "what a paw could not do at the end is the answer, whatever was to be sent" =
  Eio_main.run @@ fun env ->
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.use (fun c -> Conn.before_send c (fun resp -> if resp.status = 500 then { resp with headers = ("x-own", "1") :: resp.headers } else resp))
    |> Endpoint.use (fun c -> Conn.before_send c (fun resp -> if resp.status = 500 then resp else failwith "the sessions are away"))
    |> Endpoint.get "/page" (fun c -> Conn.text c "signed in")
    |> Endpoint.get "/rows" (fun c -> Conn.send_chunked c (fun emit -> emit "signed in"))
    |> Endpoint.get "/ws" (fun c -> Conn.upgrade c ignore)
  in
  let fails what request =
    match exchange_ ~env ~ep request with
    | answer, [ (a : Access.t) ] ->
      Hunt_unit.check what (String.starts_with ~prefix:"HTTP/1.1 500" answer && not (Hunt_unit.contains answer "signed in"));
      Hunt_unit.check (what ^ ": the other paws") (Hunt_unit.contains answer "x-own: 1");
      Hunt_unit.check (what ^ ": the log") (a.status = 500 && Hunt_unit.contains (Option.value a.error ~default:"") "the sessions are away")
    | _ -> Hunt_unit.check what false
  in
  fails "a page" (asks "GET /page");
  fails "a stream" (asks "GET /rows");
  fails "a websocket" (asks "GET /ws" ~headers:"Connection: Upgrade, close\r\nUpgrade: websocket\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n")

let%test_unit "a route says how large its body may be, and whether it is read as it comes" =
  Eio_main.run @@ fun env ->
  let length c = Conn.text c (string_of_int (String.length (Body.to_string (Conn.body c)))) in
  let ep =
    Endpoint.make ~name:"t" () |> Endpoint.max_body 1_000 |> Endpoint.post "/small" length
    |> Endpoint.post "/large" ~body:(`Whole 2_000_000) length
    |> Endpoint.post "/stream/:name" ~body:(`Stream 5_000_000) length
    |> Endpoint.post "/ignores" ~body:(`Stream 5_000_000) (fun c -> Conn.text c "no thanks")
  in
  let is what path size answers =
    let body = String.make size 'x' in
    let got = Support.exchange ~env (Support.dispatch env ep) (asks ("POST " ^ path) ~headers:(sized body) ~body ^ asks "GET /none") in
    Hunt_unit.check (what ^ ": " ^ String.sub got 0 (min 400 (String.length got))) (List.for_all (Hunt_unit.contains got) answers)
  in
  is "as much as it may" "/small" 1_000 [ "HTTP/1.1 200"; "\r\n\r\n1000"; "HTTP/1.1 404" ];
  is "more" "/small" 1_001 [ "HTTP/1.1 413"; "HTTP/1.1 404" ];
  is "much more: the answer comes all the same" "/small" 7_000_000 [ "HTTP/1.1 413" ];
  is "a route of its own" "/large" 2_000_000 [ "\r\n\r\n2000000"; "HTTP/1.1 404" ];
  is "as it comes" "/stream/x" 5_000_000 [ "\r\n\r\n5000000"; "HTTP/1.1 404" ];
  is "as it comes, and more" "/stream/x" 5_000_001 [ "HTTP/1.1 413" ];
  is "a little that nobody has read" "/ignores" 30_000 [ "no thanks"; "HTTP/1.1 404" ];
  is "a lot that nobody has read" "/ignores" 4_000_000 [ "no thanks"; "connection: close" ]

let%test_unit "what cannot be read of a body goes the way of all errors" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" () |> Endpoint.post "/" (fun c -> Conn.text c "read") |> Endpoint.post "/s" ~body:(`Stream 9_000) (fun c -> Conn.text c (Body.to_string (Conn.body c))) in
  let log = ref [] in
  let post path headers body =
    Support.exchange ~env (Support.dispatch env ep ~max_body:5 ~on_error:Request_error.as_json ~on_access:(fun a -> log := a :: !log)) (asks ("POST " ^ path) ~headers:("Connection: close\r\n" ^ headers) ~body)
  in
  let bad = "Transfer-Encoding: chunked\r\n" in
  Hunt_unit.check "too large" (Hunt_unit.contains (post "/" (sized "123456") "123456") {|"status":413|});
  Hunt_unit.check "nobody can read it" (Hunt_unit.contains (post "/" bad "x\r\n") {|"status":400|});
  Hunt_unit.check "and in the middle of a handler" (Hunt_unit.contains (post "/s" bad "1\r\nxy\r\n") {|"status":400|});
  Hunt_unit.check "a form without a boundary" (Hunt_unit.contains (post "/" (sized "x" ^ "Content-Type: multipart/form-data\r\n") "x") {|"status":400|});
  Hunt_unit.check "the log knows which, and why" (List.map (fun (a : Access.t) -> (a.path, a.status, a.error <> None)) !log = [ ("/", 400, true); ("/s", 400, true); ("/", 400, true); ("/", 413, true) ])

let%test_unit "an endpoint has answers of its own to what goes wrong, with what its paws have found out" =
  Eio_main.run @@ fun env ->
  let who = Assigns.key "who" and log = ref [] in
  let own c what =
    if Conn.path c = "/worse" then failwith "the page for it fails too";
    Http.text ~status:(Request_error.status what) ("own " ^ Option.value (Conn.get c who) ~default:"nobody")
  in
  let ep = Endpoint.make ~name:"t" () |> Endpoint.on_error own |> Endpoint.max_body 5
           |> Endpoint.use (fun c -> Conn.set_header (Conn.request_access_log (Conn.assign c who "ada") (fun a -> log := (a.path, a.status) :: !log)) "x-paw" "1")
           |> Endpoint.get "/" (fun _ -> failwith "boom") |> Endpoint.get "/worse" (fun _ -> failwith "boom")
           |> Endpoint.get "/file" (fun c -> Conn.send_file c ~path:"/is/not/there" ()) in
  let ask ?(body = "") what = Support.exchange ~env (Support.dispatch env ep) (asks what ~headers:("Connection: close\r\n" ^ if body = "" then "" else sized body) ~body) in
  let has name got parts = Hunt_unit.check name (List.for_all (Hunt_unit.contains got) parts) in
  has "what is not there" (ask "GET /none") [ " 404 "; "own ada"; "x-paw: 1" ];
  has "the wrong method" (ask "DELETE /") [ " 405 "; "own ada"; "GET, HEAD, OPTIONS" ];
  has "what a handler raises" (ask "GET /") [ " 500 "; "own ada" ];
  has "a file that is not there" (ask "GET /file") [ " 404 "; "own ada" ];
  has "a body that no paw has seen" (ask "POST /" ~body:"123456") [ " 413 "; "own nobody" ];
  has "a page for errors that fails" (ask "GET /worse") [ " 500 "; "Internal Server Error" ];
  Hunt_unit.check "its log knows them" (List.rev !log = [ ("/none", 404); ("/", 405); ("/", 500); ("/file", 404); ("/worse", 500) ])

let%test_unit "an answer can be made while the body is still read" =
  Eio_main.run @@ fun env ->
  let shout c = Conn.send_chunked c (fun emit -> let piece = Cstruct.create 1000 in
      try while true do emit (String.uppercase_ascii (Cstruct.to_string piece ~len:(Eio.Flow.single_read (Conn.body c) piece))) done with End_of_file -> ()) in
  let ep = Endpoint.make ~name:"t" () |> Endpoint.post "/" ~body:(`Stream max_int) shout in
  let body = String.make 300_000 'x' in
  let got = Support.exchange ~env (Support.dispatch env ep) (asks "POST /" ~headers:(sized body) ~body) in
  Hunt_unit.check "all of it" (String.fold_left (fun n c -> if c = 'X' then n + 1 else n) 0 got = 300_000)

let%test_unit "whoever asks for a websocket without being one is told so" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" () |> Endpoint.use (Websocket.make "/ws" ignore) in
  Hunt_unit.check "426" (Hunt_unit.contains (Support.exchange ~env (Support.dispatch env ep) (asks "GET /ws")) "HTTP/1.1 426 Upgrade Required")

let%test_unit "a hundred requests in one go have a hundred answers" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" () |> Endpoint.get "/" (fun c -> Conn.text c "hi") in
  let got = Support.exchange ~env (Support.dispatch env ep) (String.concat "" (List.init 99 (fun _ -> asks "GET /" ~headers:"")) ^ asks "GET /") in
  Hunt_unit.check "each" (count "HTTP/1.1 200" got = 100)
