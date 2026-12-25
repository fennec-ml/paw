(* Http2, over real connections, with a client that can say what no good one would. *)

type client_ = { w : Eio.Buf_write.t; r : Eio.Buf_read.t; ours : Hpack.table; theirs : Hpack.table; dispatch : Dispatch.t; env : Eio_unix.Stdenv.base }

let frame_ c ?flags kind stream payload = Frame.put c.w ~kind ?flags ~stream payload; Eio.Buf_write.flush c.w

let block_ c headers =
  let out = Buffer.create 100 in
  List.iter (fun (name, value) -> Hpack.put c.ours out name value) headers;
  Buffer.contents out

let head_ ?(meth = "GET") path = [ (":method", meth); (":scheme", "http"); (":authority", "localhost"); (":path", path) ]
let ask_ c ?(ends = true) ?meth ?(more = []) id path = frame_ c ~flags:(if ends then 5 else 4) Frame.headers id (block_ c (head_ ?meth path @ more))
let data_ c ?(ends = true) id text = frame_ c ~flags:(if ends then 1 else 0) Frame.data id text
let number_ n = let b = Bytes.create 4 in Bytes.set_int32_be b 0 (Int32.of_int n); Bytes.to_string b
let settings_ pairs = String.concat "" (List.map (fun (id, value) -> let b = Bytes.create 2 in Bytes.set_uint16_be b 0 id; Bytes.to_string b ^ number_ value) pairs)

let run_ ?(settings = []) ?timeout ?max_body ?(paths = Fun.id) test =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let endpoint = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c "home") |> paths in
  let dispatch = Support.dispatch ?timeout ?max_body env endpoint in
  let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
  Eio.Fiber.fork_daemon ~sw (fun () -> (try Eio.Switch.run (fun _ -> Support.connection dispatch ours (`Unix "")) with Eio.Io _ -> ()); Eio.Flow.close ours; `Stop_daemon);
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 20. @@ fun () ->
  let result =
    Eio.Buf_write.with_flow theirs @@ fun w ->
    let c = { w; r = Eio.Buf_read.of_flow theirs ~max_size:max_int; ours = Hpack.table (); theirs = Hpack.table (); dispatch; env } in
    Eio.Buf_write.string w Frame.preface;
    frame_ c Frame.settings 0 (settings_ settings);
    test c
  in
  Eio.Flow.close theirs;
  result

type heard_ = { status : int; headers : Headers.t; body : string; reset : int option }

(* All answers up to the end of these streams, or up to the end of the connection, which has a reason. *)
let hear_ ?(on = fun _ -> ()) c ids =
  let answers = Hashtbl.create 10 in
  let of_ id = Option.value (Hashtbl.find_opt answers id) ~default:{ status = 0; headers = []; body = ""; reset = None } in
  let rec go left =
    if left = [] then `All (List.map of_ ids)
    else
      match Frame.read c.r with
      | exception End_of_file -> `Over None
      | (frame : Frame.t) ->
        on frame;
        let id = frame.stream in
        let kind = frame.kind in
        let left_after ends = go (if ends then List.filter (( <> ) id) left else left) in
        if kind = Frame.headers then begin
          let headers = Option.get (Hpack.read c.theirs ~at_most:1_000_000 frame.payload) in
          Hashtbl.replace answers id { (of_ id) with status = int_of_string (List.assoc ":status" headers); headers };
          left_after Frame.(has frame end_stream)
        end
        else if kind = Frame.data then begin
          let so_far = of_ id in
          Hashtbl.replace answers id { so_far with body = so_far.body ^ frame.payload };
          left_after Frame.(has frame end_stream)
        end
        else if kind = Frame.rst_stream then begin Hashtbl.replace answers id { (of_ id) with reset = Some (Frame.number frame.payload 0) }; left_after true end
        else if kind = Frame.goaway && Frame.number frame.payload 4 <> 0 then `Over (Some (Frame.number frame.payload 4))
        else go left
  in
  go ids

let one_ ?on c id = match hear_ ?on c [ id ] with `All [ answer ] -> answer | _ -> { status = -1; headers = []; body = ""; reset = None }
let length_ = fun c -> Conn.text c (string_of_int (String.length (Body.to_string (Conn.body c))))
let uploads_ e = Endpoint.post "/whole" length_ e |> Endpoint.post "/stream" ~body:(`Stream 10_000_000) length_

let%test_unit "requests on one connection, and what does not belong into HTTP/2 is left out" =
  let paths = Endpoint.get "/h" (fun c -> Conn.text Conn.(set_header (set_header c "Connection" "close") "X-Yes" "a") "h") in
  run_ ~paths @@ fun c ->
  ask_ c 1 "/";
  let first = one_ c 1 in
  Hunt_unit.check "an answer" (first.status = 200 && first.body = "home");
  Hunt_unit.check "in small letters" (List.for_all (fun (name, _) -> String.lowercase_ascii name = name) first.headers);
  ask_ c 3 "/h";
  ask_ c 5 "/none";
  match hear_ c [ 3; 5 ] with
  | `All [ h; none ] ->
    Hunt_unit.check "with its headers" (Headers.get h.headers "x-yes" = Some "a" && Headers.get h.headers "connection" = None);
    Hunt_unit.check "404" (none.status = 404)
  | _ -> Hunt_unit.check "two answers" false

let%test "a slow one does not hold up the others" =
  let go, tell = Eio.Promise.create () in
  run_ ~paths:(Endpoint.get "/slow" (fun c -> Eio.Promise.await go; Conn.text c "slow")) @@ fun c ->
  ask_ c 1 "/slow";
  ask_ c 3 "/";
  let quick = one_ c 3 in
  Eio.Promise.resolve tell ();
  quick.body = "home" && (one_ c 1).body = "slow"

let%test_unit "bodies, however they come" =
  run_ ~paths:uploads_ @@ fun c ->
  let send id path pieces = ask_ c ~ends:false ~meth:"POST" id path; List.iter (data_ c ~ends:false id) pieces; data_ c id "" in
  let big = List.init 40 (fun _ -> String.make 16_000 'x') in
  let id = ref 1 in
  List.iter
    (fun path ->
      send !id path [ "abc"; "de" ];
      Hunt_unit.check path ((one_ c !id).body = "5");
      send (!id + 2) path big;
      Hunt_unit.check (path ^ ", large") ((one_ c (!id + 2)).body = "640000");
      ask_ c ~meth:"POST" (!id + 4) path;
      Hunt_unit.check (path ^ ", none") ((one_ c (!id + 4)).body = "0");
      ask_ c ~ends:false ~meth:"POST" (!id + 6) path;
      frame_ c ~flags:9 Frame.data (!id + 6) "\003abc\000\000\000";
      Hunt_unit.check (path ^ ", filled up") ((one_ c (!id + 6)).body = "3");
      id := !id + 8)
    [ "/whole"; "/stream" ]

let%test_unit "what a body may not be" =
  run_ ~paths:uploads_ ~max_body:1000 @@ fun c ->
  let post id ?(path = "/whole") more = ask_ c ~ends:false ~meth:"POST" ~more id path in
  post 1 [];
  data_ c ~ends:false 1 (String.make 1001 'x');
  Hunt_unit.check "too long" ((one_ c 1).status = 413);
  post 3 [ ("content-length", "1001") ];
  Hunt_unit.check "it says so beforehand" ((one_ c 3).status = 413);
  post 5 [ ("content-length", "3") ];
  data_ c 5 "ab";
  Hunt_unit.check "shorter than it says" ((one_ c 5).reset = Some Frame.protocol_error);
  post 7 ~path:"/stream" [ ("content-length", "3") ];
  data_ c 7 "abcd";
  Hunt_unit.check "longer" ((one_ c 7).reset = Some Frame.protocol_error);
  post 9 [ ("content-type", "multipart/form-data") ];
  Hunt_unit.check "a form that nobody can read" ((one_ c 9).status = 400);
  ask_ c ~meth:"POST" ~more:[ ("content-length", "3") ] 11 "/whole";
  Hunt_unit.check "none at all" ((one_ c 11).reset = Some Frame.protocol_error);
  ask_ c 13 "/";
  Hunt_unit.check "and it goes on" ((one_ c 13).body = "home")

let%test "whoever waits to be told so is told to go ahead" =
  run_ ~paths:uploads_ @@ fun c ->
  ask_ c ~ends:false ~meth:"POST" ~more:[ ("expect", "100-continue") ] 1 "/stream";
  let told = Frame.(let rec go () = let f = read c.r in if f.kind = headers then Hpack.read c.theirs ~at_most:1000 f.payload else go () in go ()) in
  data_ c 1 "abc";
  told = Some [ (":status", "100") ] && (one_ c 1).body = "3"

let%test_unit "nothing is sent that the client does not take" =
  let text = String.init 200_000 (fun i -> Char.chr (97 + (i mod 23))) in
  run_ ~settings:[ (4, 10) ] ~paths:(Endpoint.get "/big" (fun c -> Conn.text c text)) @@ fun c ->
  ask_ c 1 "/big";
  let got = ref 0 and most = ref 10 and all = ref 65535 in
  let on (frame : Frame.t) =
    if frame.kind = Frame.data then begin
      got := !got + String.length frame.payload;
      Hunt_unit.check "no more than that" (!got <= !most && !got <= !all);
      if !got = 10 then begin frame_ c Frame.settings 0 (settings_ [ (4, 100) ]); most := 100 end
      else if !got = !most then begin most := !most + 50_000; frame_ c Frame.window_update 1 (number_ 50_000) end;
      if !got = !all then begin all := !all + 1_000_000; frame_ c Frame.window_update 0 (number_ 1_000_000) end
    end
  in
  Hunt_unit.check "and all of it in the end" ((one_ ~on c 1).body = text)

let%test_unit "each upload gives back what it took, read or not" =
  let paths e = uploads_ e |> Endpoint.post "/unread" ~body:(`Stream 10_000_000) (fun c -> Conn.text c "no") in
  run_ ~paths @@ fun c ->
  (* four times as much as fits at once *)
  let room = ref (4 * 1024 * 1024) in
  let on (frame : Frame.t) = if frame.kind = Frame.window_update && frame.stream = 0 then room := !room + Frame.number frame.payload 0 in
  room := 65535;
  for i = 0 to 39 do
    let id = (2 * i) + 1 in
    ask_ c ~ends:false ~meth:"POST" id (if i mod 2 = 0 then "/unread" else "/stream");
    let sent = min !room 400_000 in
    Hunt_unit.check "there is room" (sent > 0);
    let rec send left = if left > 0 then begin let n = min left 16_000 in data_ c ~ends:false id (String.make n 'x'); send (left - n) end in
    send sent;
    data_ c id "";
    room := !room - sent;
    let answer = one_ ~on c id in
    Hunt_unit.check "an answer" (answer.status = 200);
    (* a ping comes back behind all that was said before *)
    frame_ c Frame.ping 0 "12345678";
    let rec pong () = let f = Frame.read c.r in on f; if f.kind <> Frame.ping then pong () in
    pong ()
  done

let%test_unit "a request that is given up ends what is done for it, and leaves room" =
  let begun = ref 0 and ended = ref 0 in
  let paths = Endpoint.get "/long" (fun c -> incr begun; Fun.protect ~finally:(fun () -> incr ended) (fun () -> Eio.Fiber.await_cancel ()) |> fun () -> Conn.text c "") in
  run_ ~paths @@ fun c ->
  for i = 0 to 299 do
    ask_ c ((2 * i) + 1) "/long";
    frame_ c Frame.rst_stream ((2 * i) + 1) (number_ Frame.cancel)
  done;
  ask_ c 601 "/";
  Hunt_unit.check "it goes on" ((one_ c 601).body = "home");
  Hunt_unit.check "all have ended" (!begun = !ended && !begun > 0)

let%test_unit "more at a time than there may be are refused, also when they are given up and go on" =
  let go, tell = Eio.Promise.create () in
  let paths = Endpoint.get "/stubborn" (fun c -> Eio.Cancel.protect (fun () -> Eio.Promise.await go); Conn.text c "") in
  run_ ~paths @@ fun c ->
  for i = 0 to 127 do
    ask_ c ((2 * i) + 1) "/stubborn";
    frame_ c Frame.rst_stream ((2 * i) + 1) (number_ Frame.cancel)
  done;
  ask_ c 257 "/";
  Hunt_unit.check "refused" ((one_ c 257).reset = Some Frame.refused_stream);
  Eio.Promise.resolve tell ();
  ask_ c 259 "/";
  frame_ c Frame.ping 0 "12345678";
  ignore (one_ c 259);
  ask_ c 261 "/";
  Hunt_unit.check "and later there is room" ((one_ c 261).body = "home")

let ends_ what code ?(first = true) say =
  let paths e = uploads_ e |> Endpoint.post "/hold" (fun _ -> Eio.Fiber.await_cancel ()) in
  run_ ~paths @@ fun c ->
  if first then begin ask_ c 1 "/"; ignore (one_ c 1) end;
  (try say c with Eio.Io _ -> ());
  match hear_ c [ 9999 ] with
  | `Over (Some got) -> Hunt_unit.check_eq what ~expected:(string_of_int code) ~got:(string_of_int got)
  | _ -> Hunt_unit.check (what ^ ": it says why it ends") false

let%test_unit "what nobody may say ends the connection" =
  let open Frame in
  ends_ "data of none" protocol_error (fun c -> data_ c 0 "a");
  ends_ "data before its headers" protocol_error (fun c -> data_ c 7 "a");
  ends_ "data behind the end" stream_closed (fun c -> ask_ c ~ends:false ~meth:"POST" 3 "/hold"; data_ c 3 "a"; data_ c 3 "a");
  ends_ "a stream of the server" protocol_error (fun c -> ask_ c 2 "/");
  ends_ "headers of none" protocol_error (fun c -> ask_ c 0 "/");
  ends_ "headers without their end" protocol_error (fun c -> frame_ c headers 3 "\x82"; frame_ c ping 0 "12345678");
  ends_ "the rest of the headers of another" protocol_error (fun c -> frame_ c headers 3 "\x82"; frame_ c ~flags:4 continuation 5 "\x84");
  ends_ "the rest of nothing" protocol_error (fun c -> frame_ c continuation 3 "\x82");
  ends_ "headers that nobody can read" compression_error (fun c -> frame_ c ~flags:5 headers 3 "\xff\xff\xff\xff\xff");
  ends_ "more filling than frame" protocol_error (fun c -> frame_ c ~flags:0xd headers 3 "\x09\x82");
  ends_ "a promise" protocol_error (fun c -> frame_ c push_promise 3 "\000\000\000\002");
  ends_ "a ping of another size" frame_size_error (fun c -> frame_ c ping 0 "1");
  ends_ "a ping of a stream" protocol_error (fun c -> frame_ c ping 1 "12345678");
  ends_ "a reset of nothing" protocol_error (fun c -> frame_ c rst_stream 99 (number_ 0));
  ends_ "a window that does not grow" protocol_error (fun c -> frame_ c window_update 0 (number_ 0));
  ends_ "a window that is too large" flow_control_error (fun c -> frame_ c window_update 0 (number_ 0x7fffffff));
  ends_ "settings of another size" frame_size_error (fun c -> frame_ c settings 0 "abc");
  ends_ "a setting that is none" protocol_error (fun c -> frame_ c settings 0 (settings_ [ (2, 2) ]));
  ends_ "a first window that is too large" flow_control_error (fun c -> frame_ c settings 0 (settings_ [ (4, 0x80000000) ]));
  ends_ "a frame that is too long" frame_size_error (fun c -> Eio.Buf_write.string c.w "\x00\x40\x01\x00\x00\x00\x00\x00\x03"; Eio.Buf_write.flush c.w)

let%test_unit "a flood of what asks for nothing ends it, too" =
  let calm = Frame.enhance_your_calm in
  let many c put = for i = 1 to 1100 do put i done; Eio.Buf_write.flush c.w in
  ends_ "pings" calm (fun c -> many c (fun _ -> Frame.put c.w ~kind:Frame.ping ~stream:0 "12345678"));
  ends_ "settings" calm (fun c -> many c (fun _ -> Frame.put c.w ~kind:Frame.settings ~stream:0 ""));
  ends_ "resets" calm (fun c ->
      many c (fun i -> Frame.put c.w ~kind:Frame.headers ~flags:5 ~stream:((2 * i) + 1) (block_ c (head_ "/")); Frame.put_number c.w ~kind:Frame.rst_stream ~stream:((2 * i) + 1) 8));
  ends_ "empty data" calm (fun c -> ask_ c ~ends:false ~meth:"POST" 3 "/stream"; many c (fun _ -> Frame.put c.w ~kind:Frame.data ~stream:3 ""));
  ends_ "headers without an end" calm (fun c -> frame_ c Frame.headers 3 "\x82"; many c (fun _ -> Frame.put c.w ~kind:Frame.continuation ~stream:3 ""))

let%test_unit "what is wrong with one request is no harm to the others" =
  run_ ~paths:uploads_ @@ fun c ->
  let reset what id code = Hunt_unit.check_eq what ~expected:(string_of_int code) ~got:(match (one_ c id).reset with Some code -> string_of_int code | None -> "none") in
  frame_ c ~flags:5 Frame.headers 1 (block_ c (head_ "/" @ [ ("connection", "close") ]));
  reset "a header of HTTP/1" 1 Frame.protocol_error;
  ask_ c ~ends:false ~meth:"POST" 3 "/stream";
  frame_ c Frame.window_update 3 (number_ 0);
  reset "a window that does not grow" 3 Frame.protocol_error;
  ask_ c ~ends:false ~meth:"POST" 5 "/stream";
  frame_ c Frame.window_update 5 (number_ 0x7fffffff);
  reset "a window that is too large" 5 Frame.flow_control_error;
  ask_ c ~more:(List.init 40 (fun i -> ("x-" ^ string_of_int i, String.make 200 'x'))) 7 "/";
  Hunt_unit.check "many headers" ((one_ c 7).status = 200);
  let long = block_ c (head_ "/" @ [ ("x-long", String.make 1000 'x') ]) in
  frame_ c ~flags:5 Frame.headers 9 (long ^ String.make 100 '\xbe');
  Hunt_unit.check "too many" ((one_ c 9).status = 431);
  frame_ c Frame.priority 9 "\000\000\000\000\001";
  frame_ c 0xbe 0 "whatever this is";
  ask_ c 11 "/";
  let last = one_ c 11 in
  Hunt_unit.check_eq "it goes on" ~expected:"200 home" ~got:(Printf.sprintf "%d %s" last.status last.body)

let%test "a handler that fails is a 500, and one that has begun its answer a reset" =
  let paths e = Endpoint.get "/a" (fun _ -> failwith "boom") e |> Endpoint.get "/b" (fun c -> Conn.send_chunked c ~content_type:"text/plain" (fun emit -> emit "a"; failwith "boom")) in
  run_ ~paths @@ fun c ->
  ask_ c 1 "/a";
  let a = one_ c 1 in
  ask_ c 3 "/b";
  let b = one_ c 3 in
  a.status = 500 && b.status = 200 && b.reset = Some Frame.internal_error

let%test "a websocket needs HTTP/1, and the client is told so" =
  run_ ~paths:(Endpoint.get "/ws" (fun c -> Conn.upgrade c ignore)) @@ fun c ->
  ask_ c 1 "/ws";
  let answer = one_ c 1 in
  answer.reset = Some Frame.http_1_1_required || answer.status = 426

let%test_unit "a body that does not go on is not waited for, and an answer without an end is" =
  let paths e = uploads_ e |> Endpoint.get "/events" (fun c -> Conn.send_chunked c ~content_type:"text/plain" (fun emit -> emit "a"; Eio.Fiber.await_cancel ())) in
  run_ ~paths ~timeout:0.05 @@ fun c ->
  ask_ c 1 "/events";
  ask_ c ~ends:false ~meth:"POST" 3 "/whole";
  ask_ c ~ends:false ~meth:"POST" 5 "/stream";
  (match hear_ c [ 3; 5 ] with `All [ a; b ] -> Hunt_unit.check "408" (a.status = 408 && b.status = 408) | _ -> Hunt_unit.check "two answers" false);
  Eio.Time.sleep (Eio.Stdenv.clock c.env) 0.15;
  ask_ c 7 "/";
  Hunt_unit.check "the connection is still there" ((one_ c 7).body = "home")

let%test "one on which nothing is asked ends" = run_ ~timeout:0.05 @@ fun c -> ask_ c 1 "/"; (one_ c 1).body = "home" && hear_ c [ 3 ] = `Over None

let%test_unit "a server that stops answers what was asked, and nothing else" =
  let go, tell = Eio.Promise.create () in
  run_ ~paths:(Endpoint.get "/slow" (fun c -> Eio.Promise.await go; Conn.text c "slow")) @@ fun c ->
  ask_ c 1 "/slow";
  frame_ c Frame.ping 0 "12345678";
  let rec until kind = let f = Frame.read c.r in if f.kind = kind then f else until kind in
  ignore (until Frame.ping);
  Drain.begin_stop c.dispatch.drain;
  let last = Frame.number (until Frame.goaway).payload 0 in
  ask_ c 3 "/";
  Eio.Promise.resolve tell ();
  (match hear_ c [ 1; 3 ] with
   | `All [ slow; late ] -> Hunt_unit.check "the first" (slow.body = "slow"); Hunt_unit.check "and not the second" (last = 1 && late.reset = Some Frame.refused_stream)
   | _ -> Hunt_unit.check "both are told" false);
  Hunt_unit.check "it is over" (hear_ c [ 5 ] = `Over None)

let%test_unit "over TLS both sides agree on it, and event streams stay when nothing else comes" =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let tls = Tls_termination.self_signed ~hosts:[ "localhost" ] () in
  let paths = Endpoint.make ~name:"t" ~hosts:[ "*" ] () |> Endpoint.get "/" (fun c -> Conn.text c (Conn.scheme c ^ " " ^ (Conn.req c).version)) in
  let endpoint = Endpoint.get "/late" (fun c -> Eio.Time.sleep (Eio.Stdenv.clock env) 0.3; Conn.text c "late") paths in
  let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
  let dispatch = Support.dispatch ~timeout:0.1 env endpoint in
  Eio.Fiber.fork_daemon ~sw (fun () -> Support.connection dispatch ~https:(Https.from (fun _ -> Some tls)) ours (`Unix ""); `Stop_daemon);
  let authenticator ?ip:_ ~host:_ _ = Ok None in
  let config = match Paw_tls.Config.client ~authenticator ~alpn_protocols:[ "h2" ] () with Ok config -> config | Error (`Msg m) -> failwith m in
  let flow = Paw_tls.Tls_eio.client_of_flow config theirs in
  Eio.Buf_write.with_flow flow @@ fun w ->
  let c = { w; r = Eio.Buf_read.of_flow flow ~max_size:max_int; ours = Hpack.table (); theirs = Hpack.table (); dispatch; env = (env :> Eio_unix.Stdenv.base) } in
  Eio.Buf_write.string w Frame.preface;
  frame_ c Frame.settings 0 "";
  ask_ c 1 "/";
  Hunt_unit.check_eq "it knows" ~expected:"https HTTP/2.0" ~got:(one_ c 1).body;
  ask_ c 3 "/late";
  Hunt_unit.check "later than any time limit" ((one_ c 3).body = "late")

let%prop "whatever comes, the server ends the connection and goes on" [@count 100] = fun (kinds : (int * int * string) list) ->
  run_ ~timeout:0.02 (fun c ->
      (try List.iter (fun (kind, stream, payload) -> frame_ c ~flags:(kind lsr 4 land 0xff) (kind land 15 mod 11) (stream land 7) payload) kinds with Eio.Io _ -> ());
      match hear_ c [ 9999 ] with `Over _ -> true | `All _ -> false | exception Eio.Io _ -> true)
