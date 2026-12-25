(* Server. *)
open Server
module CH = Http

let%test "a websocket is compressed as the client can take it" =
  let answer offer = ws_compressed (Some offer) in
  answer "permessage-deflate; client_max_window_bits" = (`Together, "permessage-deflate; client_no_context_takeover")
  && fst (answer "permessage-deflate; server_no_context_takeover") = `Each
  && contains (snd (answer "permessage-deflate; server_no_context_takeover")) "server_no_context_takeover"
  && answer "permessage-deflate; server_max_window_bits=10" = (`No, "")
  && ws_compressed (Some "x-webkit-deflate-frame") = (`No, "")
  && ws_compressed None = (`No, "")

let parse_ ?(continue = fun () -> ()) s = read_request ~continue ~timeout:Eio.Time.Timeout.none (Eio.Buf_read.of_string s) (Http_parse.make_out ())
let body_of_ = function Req p -> Some p.body | _ -> None
let is_bad_ = function Bad_request _ -> true | _ -> false

let%test "GET no body"               = body_of_ (parse_ "GET / HTTP/1.1\r\nHost: a\r\n\r\n") = Some ""
let%test "content-length body"       = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nHello") = Some "Hello"
let%test "chunked body decoded"      = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHello\r\n6\r\n World\r\n0\r\n\r\n") = Some "Hello World"
let%test "chunk extension tolerated" = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n3;x=1\r\nabc\r\n0\r\n\r\n") = Some "abc"
let%test "CL + TE rejected as smuggling" = is_bad_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\nHello")
let%test_unit "100-continue triggers callback" =
  let called = ref false in
  let _ = parse_ ~continue:(fun () -> called := true) "POST /x HTTP/1.1\r\nHost: a\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\nhi" in
  Hunt_unit.check "called" !called
let%test_unit "no Expect: callback not called" =
  let called = ref false in
  let _ = parse_ ~continue:(fun () -> called := true) "GET / HTTP/1.1\r\nHost: a\r\n\r\n" in
  Hunt_unit.check "not called" (not !called)
let%test "malformed request line"    = is_bad_ (parse_ "GARBAGE\r\n\r\n")

let%test_unit "what a proxy could read in another way is refused" =
  let body headers rest = parse_ ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n" ^ rest) in
  let refused what headers rest = Hunt_unit.check what (is_bad_ (body headers rest)) in
  let chunked = "Transfer-Encoding: chunked" in
  Hunt_unit.check "a length and chunks are fine" (body_of_ (body "Content-Length: 05" "Hello") = Some "Hello" && body_of_ (body chunked "5\r\nHello\r\n0\r\n\r\n") = Some "Hello");
  refused "two lengths" "Content-Length: 5\r\nContent-Length: 0" "Hello";
  refused "the same one twice" "Content-Length: 5\r\nContent-Length: 5" "Hello";
  refused "two encodings" (chunked ^ "\r\nTransfer-Encoding: identity") "5\r\nHello\r\n0\r\n\r\n";
  refused "a blank before the colon" "Content-Length : 5" "Hello";
  Hunt_unit.check "chunks before HTTP/1.1" (is_bad_ (parse_ ("POST /x HTTP/1.0\r\n" ^ chunked ^ "\r\n\r\n0\r\n\r\n")));
  List.iter (fun v -> refused ("a length of " ^ v) ("Content-Length: " ^ v) "Hello") [ "+5"; "0x5"; "1_0"; "5, 5"; "-1" ];
  List.iter (fun v -> refused ("an encoding " ^ v) ("Transfer-Encoding: " ^ v) "5\r\nHello\r\n0\r\n\r\n") [ "xchunked"; "gzip, chunked"; "identity" ];
  List.iter (fun v -> refused ("a chunk of " ^ v) chunked (v ^ "\r\nHello\r\n0\r\n\r\n")) [ "0_5"; "0x5"; "-5"; "+5"; " 5"; "5 "; ""; "3"; "10000000000000005"; "5;a\nb"; "5;a\rb"; "5;\000" ];
  List.iter (fun (what, chunks) -> refused what chunked chunks)
    [ ("a size that ends with LF alone", "5\nHello\r\n0\r\n\r\n"); ("a chunk that does", "5\r\nHello\n0\r\n\r\n"); ("one that ends with something else", "5\r\nHelloXX0\r\n\r\n");
      ("an end that does", "5\r\nHello\r\n0\n\n"); ("a line behind it that does", "5\r\nHello\r\n0\r\nSum: 1\nX: 2\r\n\r\n") ];
  Hunt_unit.check "what is said beside a size, and behind the last" (body_of_ (body chunked "5 ; a=\"b c\"\r\nHello\r\n0;z\r\nSum: 1\r\n\r\n") = Some "Hello");
  refused "one that is cut short" chunked "5\r\nHel";
  Hunt_unit.check "too much" (match (body "Content-Length: 99999999999999999999" "", body chunked "7fffffffffffffff\r\n") with Too_large _, Too_large _ -> true | _ -> false)

let%test_unit "a form in parts says what stands between them" =
  let form ?(body = "x") boundary = parse_ (Printf.sprintf "POST /x HTTP/1.1\r\nHost: a\r\nContent-Type: Multipart/Form-Data%s\r\nContent-Length: %d\r\n\r\n%s" boundary (String.length body) body) in
  Hunt_unit.check "seventy characters" (body_of_ (form ("; boundary=" ^ String.make 70 'a')) = Some "x");
  Hunt_unit.check "more" (is_bad_ (form ("; boundary=" ^ String.make 71 'a')));
  Hunt_unit.check "none" (is_bad_ (form ""));
  Hunt_unit.check "none, and nothing was sent" (body_of_ (form ~body:"" "") = Some "")

let%test_unit "a request says which host it is for, and once" =
  let ask version hosts = parse_ ("GET / " ^ version ^ "\r\n" ^ String.concat "" (List.map (Printf.sprintf "Host: %s\r\n") hosts) ^ "\r\n") in
  Hunt_unit.check "one" (body_of_ (ask "HTTP/1.1" [ "a" ]) = Some "");
  Hunt_unit.check "none" (is_bad_ (ask "HTTP/1.1" []));
  Hunt_unit.check "two" (is_bad_ (ask "HTTP/1.1" [ "a"; "b" ]) && is_bad_ (ask "HTTP/1.0" [ "a"; "a" ]));
  Hunt_unit.check "none before HTTP/1.1" (body_of_ (ask "HTTP/1.0" []) = Some "")

(* what is read of a client that sends each part so many seconds after the one before, and then nothing more; and when, with a timeout
   of thirty seconds *)
let sent_ parts =
  Fast_clock.run @@ fun ~timeout ~sleep ~now ->
  let module Client = struct
    type t = (float * string) list ref
    let read_methods = []
    let single_read parts into =
      match !parts with
      | [] -> Eio.Fiber.await_cancel ()
      | (seconds, part) :: rest ->
        sleep seconds;
        let n = min (String.length part) (Cstruct.length into) in
        Cstruct.blit_from_string part 0 into 0 n;
        parts := if n = String.length part then rest else (0., String.sub part n (String.length part - n)) :: rest;
        n
  end in
  let r = Eio.Buf_read.of_flow (Eio.Resource.T (ref parts, Eio.Flow.Pi.source (module Client))) ~max_size:(16 * 1024 * 1024) in
  let request = read_request ~continue:ignore ~timeout:(timeout 30.) r (Http_parse.make_out ()) in
  let what = match request with Req p -> `Request (String.length p.body) | Conn_eof -> `End | Too_slow _ -> `Too_slow | Bad_request _ | Too_large _ -> `Bad in
  (what, now ())

let every_ seconds part n = List.init n (fun _ -> (seconds, part))
let post_ headers = (0., "POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n")

let%test "one that says nothing is let go without a word" = sent_ [] = (`End, 30.)
let%test "a request may begin late, and still has time for its head" = sent_ [ (29., "GET / HTTP/1.1\r\n"); (29., "Host: a\r\n\r\n") ] = (`Request 0, 58.)
let%test "a head that comes letter by letter gets no longer than one that does not come" = sent_ ((0., "GET /") :: every_ 1. "a" 100) = (`Too_slow, 30.)
let%test "a large body may take as long as it does while it goes on" = sent_ (post_ "Content-Length: 1000000" :: every_ 25. (String.make 20_000 'x') 50) = (`Request 1_000_000, 1250.)
let%test "one that trickles is not waited for" = sent_ (post_ "Content-Length: 1000000" :: every_ 1. "xxxx" 1000) = (`Too_slow, 30.)
let%test "nor one that does not come" = sent_ [ post_ "Content-Length: 5" ] = (`Too_slow, 30.)
let%test "chunks may take as long while they go on" =
  sent_ ((post_ "Transfer-Encoding: chunked" :: every_ 25. ("4e20\r\n" ^ String.make 20_000 'x' ^ "\r\n") 50) @ [ (0., "0\r\n\r\n") ]) = (`Request 1_000_000, 1250.)
let%test "small ones that trickle are not waited for" = sent_ (post_ "Transfer-Encoding: chunked" :: every_ 1. "1\r\nx\r\n" 1000) = (`Too_slow, 30.)

let jreq_ = CH.make_request ~meth:CH.GET ~path:"/" ()
let%test "json_escape: quote + backslash" = json_escape {|a"b\c|} = {|a\"b\\c|}
let%test "json_on_error: 404 is JSON" =
  let r = json_on_error (No_route jreq_) in
  r.CH.status = 404 && contains r.CH.body {|"error":"Not Found"|} && contains r.CH.body {|"status":404|} && Headers.get r.CH.headers "content-type" = Some "application/json; charset=utf-8"
let%test "json_on_error: 405 stays JSON and keeps Allow" =
  let r = json_on_error (Method_not_allowed (jreq_, [ CH.GET ])) in
  r.CH.status = 405 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS" && contains r.CH.body {|"status":405|}

let amiss_ ?(meth = CH.GET) allowed = resolve_miss ~on_error:default_on_error (CH.make_request ~meth ~path:"/x" ()) allowed
let%test "allow_header adds HEAD for GET and always OPTIONS, canonical order" = allow_header [ CH.POST; CH.GET ] = "GET, HEAD, POST, OPTIONS"
let%test "allow_header: a lone POST gains OPTIONS but not HEAD" = allow_header [ CH.POST ] = "POST, OPTIONS"
let%test "empty allowed → 404 (path absent)" = (amiss_ []).CH.status = 404
let%test "wrong method on an existing path → 405" = (amiss_ ~meth:CH.DELETE [ CH.GET; CH.POST ]).CH.status = 405
let%test "405 carries the Allow header" = Headers.get (amiss_ ~meth:CH.DELETE [ CH.GET ]).CH.headers "allow" = Some "GET, HEAD, OPTIONS"
let%test "OPTIONS on an existing path → automatic 204 + Allow" =
  let r = amiss_ ~meth:CH.OPTIONS [ CH.GET; CH.POST ] in
  r.CH.status = 204 && Headers.get r.CH.headers "allow" = Some "GET, HEAD, POST, OPTIONS"
let%test "OPTIONS on an absent path is still a 404" = (amiss_ ~meth:CH.OPTIONS []).CH.status = 404
let%test_unit "a custom on_error 405 is backstopped with Allow" =
  let on_error = function Method_not_allowed _ -> CH.text ~status:405 "nope" | e -> default_on_error e in
  let r = resolve_miss ~on_error (CH.make_request ~meth:CH.PUT ~path:"/x" ()) [ CH.GET ] in
  Hunt_unit.check "body is the custom one" (r.CH.body = "nope");
  Hunt_unit.check "Allow stamped by the server" (Headers.get r.CH.headers "allow" = Some "GET, HEAD, OPTIONS")

let status_of_ c = match Conn.resp c with Some r -> r.CH.status | None -> 0
let req_ = CH.make_request ~meth:CH.GET ~path:"/" ()

let%test "normal handler → 200" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 (fun c -> Conn.text c "ok") req_) = 200

let%test "hung handler → 503 [budget 250ms: waits out its 50 ms deadline]" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:0.05 (fun _ -> Eio.Fiber.await_cancel ()) req_) = 503

let%test "throwing handler → 500" =
  Eio_main.run @@ fun env ->
  status_of_ (run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 (fun _ -> failwith "boom") req_) = 500

let%test_unit "a failed request keeps what the paws around its handler set up, and nothing that it had prepared itself" =
  Eio_main.run @@ fun env ->
  let logger c = Conn.before_send (Conn.request_access_log c ignore) (fun r -> { r with CH.headers = ("x-paw", "1") :: r.CH.headers }) in
  let handler c = ignore (Conn.set_header (logger c) "x-own" "1"); failwith "boom" in
  let c = run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:default_on_error ~timeout:1.0 handler req_ in
  let sent = Headers.get (Conn.apply_before_send c (Option.get (Conn.resp c))).CH.headers in
  Hunt_unit.check "it is logged, with its reason" (Conn.access_sink c <> None && Conn.error c = Some {|Failure("boom")|});
  Hunt_unit.check "a paw's header is there, the handler's is not" (sent "x-paw" = Some "1" && sent "x-own" = None);
  Hunt_unit.check "nobody caches it" (sent "cache-control" = Some "no-store");
  let refuse = function Handler_exception _ -> CH.text ~status:404 "Not here" | e -> default_on_error e in
  let c = run_handler ~clock:(Eio.Stdenv.clock env) ~on_error:refuse ~timeout:1.0 handler req_ in
  Hunt_unit.check "a refusal is an answer, not a failure" (status_of_ c = 404 && Conn.error c = None)

let%test_unit "sub-fibers cancelled at deadline [budget 250ms: waits out its deadline]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t0 = Eio.Time.now clock in
  let c = run_handler ~clock ~on_error:default_on_error ~timeout:0.05
    (fun c -> Eio.Fiber.both (fun () -> Eio.Time.sleep clock 10.0) (fun () -> Eio.Time.sleep clock 10.0); c) req_ in
  Hunt_unit.check "returns at deadline, not after 10s" (Eio.Time.now clock -. t0 < 1.0);
  Hunt_unit.check "503" (status_of_ c = 503)

(* The flagship proof: a self-signed cert terminates TLS in-process, and the very HTTPS client the
   ACME client uses round-trips a request whose handler sees [Conn.scheme = "https"]. Over a genuine
   TLS handshake on loopback — no openssl, no proxy — this locks BOTH that scheme=https propagates
   (so Secure cookies / force-https work over in-process HTTPS) AND that {!Tls_termination.self_signed}
   produces a server a real client can talk to. *)
let self_signed_ () = Tls_termination.self_signed ~hosts:[ "localhost" ] ()

let%test "in-process TLS: real handshake + the handler sees scheme=https [budget 300ms: a real TLS handshake over loopback]" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and fs = Eio.Stdenv.fs env in
  let now () = Eio.Time.now clock in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let cfg = self_signed_ () in
  (* an endpoint that simply echoes the request's scheme back as the body *)
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c (Conn.scheme c)) in
  let resolve ~host:_ = [ Endpoint.handler ep ] in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:(fun _ -> ()) (fun flow addr ->
          handle_conn ~now ~clock ~timeout ~request_timeout:5.0 ~fs ~on_error:default_on_error ~https:(Https.from (fun _ -> Some cfg)) ~resolve flow addr));
  (* an inline TLS client to the EXACT bound loopback address — deterministic (no DNS / IPv4-vs-IPv6
     ambiguity). The accept-all authenticator stands in for "trust the dev cert". *)
  let authenticator : X509.Authenticator.t = fun ?ip:_ ~host:_ _ -> Ok None in
  let cconf = match Tls.Config.client ~authenticator () with Ok c -> c | Error (`Msg m) -> failwith m in
  let raw = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let tls = Tls_eio.client_of_flow cconf raw in
  Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" tls;
  let response = Eio.Buf_read.take_all (Eio.Buf_read.of_flow tls ~max_size:65536) in
  (* status line "HTTP/1.1 200 OK" + the handler's scheme echo as the body *)
  contains response " 200 " && String.length response >= 5 && String.sub response (String.length response - 5) 5 = "https"

let%test_unit "one that begins no TLS, or something else, is let go" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and tls = self_signed_ () in
  let https = Https.from (fun _ -> Some tls) in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 0.01 in
  let says words =
    Eio.Switch.run @@ fun sw ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Flow.copy_string words theirs;
    let serve () = handle_conn ~now:(fun () -> 0.) ~clock ~timeout ~request_timeout:0. ~fs:(Eio.Stdenv.fs env) ~on_error:default_on_error ~https ~resolve:(fun ~host:_ -> []) ours (`Unix "") in
    Eio.Time.with_timeout_exn clock 5. serve
  in
  says "";
  says "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

(* what comes back for it, and what the log has of it *)
let exchange_ ~env ~ep request =
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and accesses = ref [] in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:ignore
        (handle_conn
           ~now:(fun () -> Eio.Time.now clock)
           ~clock ~timeout ~request_timeout:5.0 ~fs:(Eio.Stdenv.fs env) ~on_error:default_on_error
           ~on_access:(fun a -> accesses := a :: !accesses)
           ~allowed:(fun ~host:_ ~path -> Endpoint.allowed_methods ep ~path)
           ~resolve:(fun ~host:_ -> [ Endpoint.handler ep ])));
  let client = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string request client;
  let answer = Eio.Buf_read.take_all (Eio.Buf_read.of_flow client ~max_size:1_000_000) in
  (answer, !accesses)

let serve_one_ ~env ~ep request = fst (exchange_ ~env ~ep request)

(* a GET+POST endpoint, so the path exists for GET/HEAD/POST/OPTIONS but not DELETE *)
let getpost_ep_ () = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "home") |> Endpoint.post "/" (fun c -> Conn.text c "made")

let%test "wire: wrong method on an existing path → 405 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "DELETE / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 405 " && contains (String.lowercase_ascii resp) "allow:" && contains resp "GET" && contains resp "POST" && contains resp "OPTIONS"

let%test "wire: OPTIONS with no explicit handler → automatic 204 + Allow" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "OPTIONS / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 204 " && contains (String.lowercase_ascii resp) "allow:"

let%test "wire: an unknown path is still a 404" =
  Eio_main.run @@ fun env ->
  let resp = serve_one_ ~env ~ep:(getpost_ep_ ()) "DELETE /nope HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" in
  contains resp " 404 "

let access_of_ ~env ~ep request = match exchange_ ~env ~ep request with _, access :: _ -> Some access | _, [] -> None

(* an endpoint that answers a known, large-enough body so we can assert the post-finalize byte count *)
let body_ep_ body = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/p" (fun c -> Conn.text c body)

let%test_unit "on_access: method/path/status/bytes captured post-finalize" =
  Eio_main.run @@ fun env ->
  (* a small body (< the compress threshold) so post-finalize bytes == the body length exactly *)
  let body = "hello access" in
  match access_of_ ~env ~ep:(body_ep_ body) "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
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
  match access_of_ ~env ~ep:(body_ep_ body) "GET /p HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 200 && a.Access.bytes > 0 && a.Access.bytes < String.length body / 10

let%test "on_access: a throwing handler is logged as a 500 with the error message" =
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/boom" (fun _ -> failwith "kaboom") in
  match access_of_ ~env ~ep "GET /boom HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" with
  | None -> false
  | Some a -> a.Access.status = 500 && (match a.Access.error with Some m -> contains m "kaboom" | None -> false)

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
      Hunt_unit.check what (a.status = status && contains answer (string_of_int status) && (bytes < 0 || a.bytes = bytes) && match (error, a.error) with None, None -> true | Some e, Some why -> contains why e | _ -> false)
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
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env and fs = Eio.Stdenv.fs env in
  let now () = Eio.Time.now clock in
  let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) 5.0 in
  let buf = Buffer.create 128 in
  (* mount the logger exactly as userland does, forcing Logfmt + the test sink so the assertion is
     format-stable and capture-able *)
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.use (Logger.make ~format:Logger.Logfmt ~sink:(Buffer.add_string buf) ())
    |> Endpoint.get "/p" (fun c -> Conn.text c "hello logger")
  in
  let resolve ~host:_ = [ Endpoint.handler ep ] in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Net.accept_fork ~sw sock ~on_error:(fun _ -> ()) (fun flow addr ->
          (* NOTE: no ~on_access — the only logging path is the conn sink the paw installed *)
          handle_conn ~now ~clock ~timeout ~request_timeout:5.0 ~fs ~on_error:default_on_error ~resolve flow addr));
  let raw = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string "GET /p HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" raw;
  let _ = Eio.Buf_read.take_all (Eio.Buf_read.of_flow raw ~max_size:65536) in
  let out = Buffer.contents buf in
  Hunt_unit.check "the logger emitted a line" (String.length out > 0);
  Hunt_unit.check "line carries method=GET" (contains out "method=GET");
  Hunt_unit.check "line carries path=/p" (contains out "path=/p");
  Hunt_unit.check "line carries status=200" (contains out "status=200");
  Hunt_unit.check "line carries the byte count" (contains out (Printf.sprintf "bytes=%d" (String.length "hello logger")))

let%test "an accepted connection has TCP_NODELAY set" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let sock = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr sock with `Tcp (_, p) -> p | _ -> 0 in
  let nodelay flow = match Eio_unix.Resource.fd_opt flow with
    | Some fd -> Eio_unix.Fd.use_exn "t" fd (fun u -> Unix.getsockopt u Unix.TCP_NODELAY) | None -> false in
  let _client = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let flow, _ = Eio.Net.accept ~sw sock in
  let before = nodelay flow in
  no_delay flow;
  (not before) && nodelay flow

let%test "what a server tells: every address, in development where each endpoint is, and whether others can come" =
  in_words { addresses = [ "0.0.0.0:8080"; "[::]:8080" ]; plain = []; urls = [] } = "serving on 0.0.0.0:8080 and [::]:8080"
  && in_words { addresses = [ "0.0.0.0:443"; "[::]:443" ]; plain = [ "0.0.0.0:80"; "[::]:80" ]; urls = [] }
     = "serving on 0.0.0.0:443 and [::]:443. Who comes to 0.0.0.0:80 and [::]:80 with plain HTTP is sent there"
  && in_words { addresses = [ "127.0.0.1:8080" ]; plain = []; urls = [] } = "serving on 127.0.0.1:8080, for this machine only"
  && in_words { addresses = [ "127.0.0.1:4000"; "127.0.0.1:4001"; "127.0.0.1:4002" ]; plain = []; urls = [ ("web", "http://localhost:4001"); ("admin", "http://localhost:4002") ] }
     = "serving web at http://localhost:4001 and admin at http://localhost:4002, on 127.0.0.1:4000, 127.0.0.1:4001 and 127.0.0.1:4002, for this machine only"

let%test "a server domain allocates into a 1M-word minor heap once it has sized it, on every domain" =
  Unix.putenv "OCAMLRUNPARAM" "";
  let sized () = size_minor_heap (); (Gc.get ()).Gc.minor_heap_size in
  sized () >= minor_heap_words && Domain.join (Domain.spawn sized) >= minor_heap_words

let%test "dev_urls: the ports run will bind, in declaration order, known before the bind" =
  let ep name hosts = Endpoint.make ~name ~hosts () in
  match Host_router.build [ ("web", [ "*" ], ep "web" [ "*" ]); ("app", [ "app.localhost" ], ep "app" [ "app.localhost" ]) ] with
  | Error _ -> false
  | Ok router ->
    let saved = Sys.getenv_opt (Setting.name "PORT") in
    Unix.putenv (Setting.name "PORT") "9183";
    let urls = dev_urls router in
    Unix.putenv (Setting.name "PORT") (Option.value saved ~default:"");
    List.sort compare urls = [ ("app", "http://localhost:9185"); ("web", "http://localhost:9184") ]

(* a free loopback port: bind 0, read it back, release it *)
let free_port_ () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt s Unix.SO_REUSEADDR true;
  Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let p = match Unix.getsockname s with Unix.ADDR_INET (_, p) -> p | _ -> 0 in
  Unix.close s;
  p

(* the server of a test is for this machine only: a firewall may ask about each new program that listens to others *)
let at_ ?(host = "127.0.0.1") port = Support.with_env [ (Setting.name "PORT", string_of_int port); (Setting.name "HOST", host) ]

let%test "shutdown: an idle keep-alive connection doesn't hold SIGTERM; a request being answered finishes with connection: close [budget 600ms: a 150 ms request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "hi")
    |> Endpoint.get "/slow" (fun c -> Eio.Time.sleep clock 0.15; Conn.text c "late")
  in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let listening, ready = Eio.Promise.create () in
    let finished = ref None and slow = ref "" and idle_rest = ref None and signalled = ref infinity in
    Eio.Switch.run (fun sw ->
        Eio.Fiber.fork ~sw (fun () ->
            let r = run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router in
            finished := Some (r, Eio.Time.now clock -. !signalled));
        Eio.Promise.await listening;
        let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
        (* an idle keep-alive connection: one answered request, then silence *)
        let idle = Eio.Net.connect ~sw net addr in
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" idle;
        let idle_r = Eio.Buf_read.of_flow idle ~max_size:65536 in
        ignore (Eio.Buf_read.line idle_r);
        (* a request still being answered when the signal lands *)
        Eio.Fiber.fork ~sw (fun () ->
            let c = Eio.Net.connect ~sw net addr in
            Eio.Flow.copy_string "GET /slow HTTP/1.1\r\nHost: x\r\n\r\n" c;
            slow := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
        Eio.Time.sleep clock 0.03;
        signalled := Eio.Time.now clock;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        (* the server closes the idle connection: reading it ends instead of blocking *)
        idle_rest := Some (Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Buf_read.take_all idle_r))));
    (* returned well inside the 10 s grace: the idle connection held nothing *)
    (match !finished with Some (Ok (), took) -> took < 1.0 | _ -> false)
    && (match !idle_rest with Some (Ok _) -> true | _ -> false)
    && contains !slow "late"
    && contains (String.lowercase_ascii !slow) "connection: close"

let%test "shutdown: a connection accepted before the signal whose request arrives just after is answered, not closed empty [budget 600ms: a 10 ms late request drains]" =
  let port = free_port_ () in
  at_ port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and net = Eio.Stdenv.net env in
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        (* connected (the server accepts it) — then the signal — then the request *)
        let c = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
        Eio.Time.sleep clock 0.01;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        Eio.Time.sleep clock 0.01;
        Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\n\r\n" c;
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536));
    contains !answer " 200 " && contains !answer "still answered"

let this_machine = Eio.Net.Ipaddr.V4.loopback

(* runs [test] beside a server for this endpoint, and ends it *)
let beside_server_ ?host ?timeout ?max_conns ?on_access endpoint test =
  let port = free_port_ () in
  at_ ?host port @@ fun () ->
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env and listening, ready = Eio.Promise.create () in
  let router = Result.get_ok (Host_router.build [ ("t", [ "*" ], endpoint) ]) in
  let connect ~sw address = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (address, port)) in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () -> ignore (run ?timeout ?max_conns ?on_access ~dev:false ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
  Eio.Promise.await listening;
  Fun.protect ~finally:(fun () -> Unix.kill (Unix.getpid ()) Sys.sigterm) (fun () -> test ~clock ~connect)

let%test_unit "who takes nothing, or does not come to an end, holds no place for long [budget 1s: each has its time]" =
  let path = Filename.temp_file "paw" ".bin" and large = String.make 10_000_000 'x' and log = ref [] in
  Out_channel.with_open_bin path (fun out -> output_string out large);
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  let endpoint =
    Endpoint.make ~name:"t" ~hosts:[ "*" ] ()
    |> Endpoint.get "/" (fun c -> Conn.text c "still answered")
    |> Endpoint.get "/large" (fun c -> Conn.text c large)
    |> Endpoint.get "/file" (fun c -> Conn.send_file c ~path ())
    |> Endpoint.get "/stream" (fun c -> Conn.send_chunked c ~content_type:"text/plain" (fun emit -> while true do emit large done))
  in
  let get path = "GET " ^ path ^ " HTTP/1.1\r\nHost: x\r\n\r\n" in
  let test ~clock ~connect =
    (* there is one place, and somebody waits for it *)
    let then_another (what, words) =
      Eio.Switch.run @@ fun sw ->
      let say words = let c = connect ~sw this_machine in Eio.Flow.copy_string words c; c in
      ignore (say words);
      let first_line () = Eio.Buf_read.line (Eio.Buf_read.of_flow (say (get "/")) ~max_size:65536) in
      match Eio.Time.with_timeout_exn clock 2. first_line with
      | line -> Hunt_unit.check what (contains line " 200 ")
      | exception Eio.Time.Timeout -> Hunt_unit.check (what ^ " holds its place") false
    in
    List.iter then_another
      [ ("nothing taken of a page", get "/large"); ("nothing of a file", get "/file"); ("nothing of a stream", get "/stream"); ("nothing said", "");
        ("half a head", "GET / HTTP/1.1\r\nHo"); ("half a body", "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\n\r\nhalf") ]
  in
  beside_server_ ~timeout:0.05 ~max_conns:1 ~on_access:(fun a -> log := (a.path, a.status) :: !log) endpoint test;
  Hunt_unit.check "what the log has of them" (List.filter (fun (path, _) -> path <> "/") (List.rev !log) = [ ("/large", 200); ("/file", 200); ("/stream", 200); ("", 408); ("", 408) ])

let%test_unit "in production every address of the machine is served, and with PAW_HOST that one alone [budget 500ms: two servers]" =
  (* the address that this machine would send from; nothing is sent *)
  let own =
    let socket = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
    match Unix.connect socket (ADDR_INET (Unix.inet_addr_of_string "192.0.2.1", 9)); Unix.getsockname socket with
    | ADDR_INET (address, _) -> Eio_unix.Net.Ipaddr.of_unix address
    | ADDR_UNIX _ | (exception Unix.Unix_error _) -> Hunt_unit.skip "this machine has no address in a network"
  in
  let who = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c ("you are " ^ Option.value (Conn.remote_ip c) ~default:"nobody")) in
  let answers ~connect address =
    Eio.Switch.run @@ fun sw ->
    match connect ~sw address with
    | c -> Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" c; contains (Eio.Buf_read.take_all (Eio.Buf_read.of_flow c ~max_size:65536)) ("you are " ^ Ip.to_string address)
    | exception Eio.Io (Eio.Net.E (Connection_failure _), _) -> false
  in
  let served ?host () = beside_server_ ?host who (fun ~clock:_ ~connect -> List.map (answers ~connect) [ own; this_machine; Eio.Net.Ipaddr.V6.loopback ]) in
  Hunt_unit.check "all, each client with its address as it writes it" (served ~host:"" () = [ true; true; true ]);
  Hunt_unit.check "one" (served ~host:"127.0.0.1" () = [ false; true; false ])

let%test_unit "websockets that break off without a word give their places back, and a failure of the app in one is in the log" =
  let log = ref [] and closed = ref 0 in
  let join (ch : Ws_channel.t) = ch.on_text <- failwith; ch.on_close <- (fun () -> incr closed) in
  let endpoint = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.use (Websocket.make "/ws" join) |> Endpoint.get "/" (fun c -> Conn.text c "still answered") in
  let test ~clock ~connect =
    let ask ?(say = ignore) head =
      Eio.Switch.run @@ fun sw ->
      let c = connect ~sw this_machine in
      Eio.Flow.copy_string (head ^ "\r\nHost: x\r\n\r\n") c;
      let first = Eio.Buf_read.line (Eio.Buf_read.of_flow c ~max_size:65536) in
      say c; first
    in
    let upgrade = "GET /ws HTTP/1.1\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==" in
    for _ = 1 to 5 do ignore (ask upgrade) done;
    ignore (ask upgrade ~say:(fun c -> Eio.Buf_write.with_flow c (fun w -> Ws.write_masked_frame w { Ws.fin = true; rsv1 = false; opcode = Ws.Text; payload = "no such room" })));
    Hunt_unit.check "still answered" (contains (ask "GET / HTTP/1.1") " 200 ");
    while !log = [] || !closed < 6 do Eio.Time.sleep clock 0.001 done
  in
  beside_server_ ~max_conns:2 ~on_access:(fun a -> log := a :: !log) endpoint test;
  Hunt_unit.check "each is closed once" (!closed = 6);
  Hunt_unit.check "the failure is told"
    (List.exists (fun (a : Access.t) -> a.meth = "WS" && a.path = "/ws" && a.status = 500 && match a.error with Some e -> contains e "no such room" | None -> false) !log)

let%test "dev: a connection made while no server runs waits in the inherited socket and is answered by the next server" =
  let port = free_port_ () in
  let held = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt held Unix.SO_REUSEADDR true;
  Unix.bind held (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen held 16;
  (* the client connects BEFORE any server exists: the kernel queues it on the held socket *)
  let client = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect client (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let request = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring client request 0 (String.length request));
  Support.with_env [ (Setting.name "PORT", string_of_int port) ] @@ fun () ->
  Eio_main.run @@ fun env ->
  let ep = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "queued and answered") in
  match Host_router.build [ ("t", [ "*" ], ep) ] with
  | Error _ -> false
  | Ok router ->
    let answer = ref "" in
    Eio.Switch.run (fun sw ->
        let listening, ready = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () -> ignore (run ~dev:true ~held:[ (port, held) ] ~parallelism:1 ~on_listen:(fun _ -> Eio.Promise.resolve ready ()) ~env router));
        Eio.Promise.await listening;
        let flow = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true client in
        answer := Eio.Buf_read.take_all (Eio.Buf_read.of_flow flow ~max_size:65536);
        Unix.kill (Unix.getpid ()) Sys.sigterm);
    contains !answer " 200 " && contains !answer "queued and answered"
