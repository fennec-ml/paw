(* Client. *)
open Client

(* what comes of calling a server that says [says], whatever it is asked, and does not end the connection unless it [ends] *)
let told_ ?(ends = false) ?(patience = 5.) ?at_most ?(meth = "GET") says =
  let serves flow =
    ignore (Eio.Flow.single_read flow (Cstruct.create 4096));
    Eio.Flow.copy_string says flow;
    if not ends then Eio.Fiber.await_cancel ()
  in
  Wire.run serves @@ fun ~net ~port ->
  match request ~net ~patience ?at_most ~meth (Printf.sprintf "http://127.0.0.1:%d/" port) with
  | { status; body; _ } -> Printf.sprintf "%d %S" status body
  | exception Failure why -> (
    let named = Printf.sprintf "127.0.0.1:%d " port in
    match Hunt_unit.contains why named with true -> String.sub why (String.length named) (String.length why - String.length named) | false -> why)

let%test_unit "an answer is read to its end, wherever that is [budget 500ms: real connections]" =
  let says what ?ends ?meth ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?meth ("HTTP/1.1 " ^ answer)) in
  says "with a length" ~expected:{|200 "ok"|} "200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "told twice" ~expected:{|200 "ok"|} "200 OK\r\ncontent-length: 2, 2\r\n\r\nok";
  says "in chunks" ~expected:{|200 "hello world"|} "200 OK\r\nTransfer-Encoding: Chunked\r\n\r\n5;x=y\r\nhello\r\n6 \r\n world\r\n0\r\nSum: 1\r\n\r\n";
  says "until the end" ~ends:true ~expected:{|200 "to here"|} "200\r\n\r\nto here";
  says "after others" ~expected:{|200 "ok"|} "100 Continue\r\n\r\nHTTP/1.1 103 Early Hints\r\nLink: </a.css>\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "with nothing in it" ~expected:{|204 ""|} "204 No Content\r\n\r\n";
  says "nothing new" ~expected:{|304 ""|} "304 Not Modified\r\nContent-Length: 5\r\n\r\n";
  says "only its head" ~meth:"HEAD" ~expected:{|200 ""|} "200 OK\r\nContent-Length: 5\r\n\r\n";
  says "that it is not there" ~expected:{|404 "no"|} "404 Not Found\r\nContent-Length: 2\r\n\r\nno"

let%test_unit "one that is not whole is none, and says why [budget 1s: real connections]" =
  let says what ?ends ?patience ?at_most ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?patience ?at_most answer) in
  let ok = "HTTP/1.1 200 OK\r\n" and ends = true in
  let chunked = ok ^ "Transfer-Encoding: chunked\r\n\r\n" and room = "has an answer of more than 10 bytes, which is all that is taken here" in
  says "nothing" ~ends "" ~expected:"has ended the connection without an answer";
  says "nothing, and stays" ~patience:0.02 "" ~expected:"has sent nothing for 0.02 s";
  says "half of the head" ~ends (ok ^ "Content-Le") ~expected:"has ended the connection without an answer";
  says "half of it" ~ends (ok ^ "Content-Length: 500\r\n\r\n{\"token\":") ~expected:"has cut off its answer, after 9 of 500 bytes";
  says "half of a chunk" ~ends (chunked ^ "5\r\nhello\r\n6\r\n wo") ~expected:"has cut off its answer, after 8 bytes";
  says "no last chunk" ~ends (chunked ^ "5\r\nhello\r\n") ~expected:"has cut off its answer, after 5 bytes";
  says "too much, as it says" ~at_most:10 (ok ^ "Content-Length: 11\r\n\r\n") ~expected:room;
  says "too much in chunks" ~at_most:10 (chunked ^ "5\r\nhello\r\nffffff\r\n") ~expected:room;
  says "too much without a word" ~at_most:10 (ok ^ "\r\nhello world") ~expected:room;
  says "two lengths" (ok ^ "Content-Length: 5\r\nContent-Length: 6\r\n\r\n") ~expected:{|sends an answer without a length: "5, 6"|};
  says "no length" (ok ^ "Content-Length: many\r\n\r\n") ~expected:{|sends an answer without a length: "many"|};
  says "a chunk without one" (chunked ^ "hello\r\n") ~expected:{|sends a chunk without a length: "hello"|};
  says "a longer chunk" (chunked ^ "2\r\nhello\r\n") ~expected:"sends a chunk that is longer than it says";
  says "packed" (ok ^ "Transfer-Encoding: gzip, chunked\r\n\r\n") ~expected:"sends its answer as gzip, chunked, which is not understood here";
  says "of another protocol" "220 mail.example.com ESMTP\r\n" ~expected:{|speaks no HTTP here: it begins with "220 mail.example.com ESMTP"|};
  says "headers without an end" (ok ^ String.concat "" (List.init 9 (fun _ -> "A: " ^ String.make 8000 'a' ^ "\r\n"))) ~expected:"sends more than 64 KB of headers";
  says "a line without an end" (ok ^ "A: " ^ String.make 70_000 'a') ~expected:"sends a line of more than 64 KB";
  says "hints without an end" (String.concat "" (List.init 3000 (fun _ -> "HTTP/1.1 103 Early\r\n\r\n"))) ~expected:"sends more than 64 KB of headers"

let%test_unit "one that has come counts, also when the server takes no more [budget 500ms: ten megabytes that nobody takes]" =
  let serves flow = Eio.Flow.copy_string "HTTP/1.1 413 Too Large\r\nContent-Length: 0\r\n\r\n" flow; Eio.Fiber.await_cancel () in
  Wire.run serves @@ fun ~net ~port ->
  let answer = request ~net ~meth:"PUT" ~body:(String.make 10_000_000 'x') (Printf.sprintf "http://127.0.0.1:%d/" port) in
  Hunt_unit.check "it does not wait for the rest to go" (answer.status = 413)

(* ---- against a server of our own ---- *)

(* what has come here: how many connections there were, and each request *)
type seen = { mutable connections : int; mutable asked : string list }

(* [answers n request] is what the [n]th request of a connection gets, or nothing, and then the server hangs up *)
let served_ answers use =
  let seen = { connections = 0; asked = [] } in
  let serves flow =
    seen.connections <- seen.connections + 1;
    let r = Eio.Buf_read.of_flow ~max_size:1_000_000 flow in
    let rec go n =
      match Eio.Buf_read.peek_char r with
      | None -> ()
      | Some _ -> (
        let rec head () = match Eio.Buf_read.line r with "" -> [] | line -> line :: head () in
        let head = head () in
        let length = List.find_map (fun line -> Scanf.sscanf_opt line "Content-Length: %d" Fun.id) head in
        let body = Eio.Buf_read.take (Option.value length ~default:0) r in
        let text = String.concat "\n" (head @ [ body ]) in
        seen.asked <- text :: seen.asked;
        match answers n text with None -> () | Some answer -> Eio.Flow.copy_string ("HTTP/1.1 " ^ answer) flow; go (n + 1))
    in
    go 1
  in
  Wire.run serves (fun ~net ~port -> use ~net ~seen (Printf.sprintf "http://127.0.0.1:%d" port))

let sized_ ?(status = "200 OK") ?(more = "") text = Some (Printf.sprintf "%s\r\nContent-Length: %d\r\n%s\r\n%s" status (String.length text) more text)

let%test_unit "one connection serves many calls [budget 500ms: real connections]" =
  let again answers = served_ answers @@ fun ~net ~seen url ->
    keeping (fun () -> List.iter (fun n -> Hunt_unit.check_eq "each its own" ~expected:(string_of_int n) ~got:(request ~net (Printf.sprintf "%s/%d" url n)).body) [ 1; 2; 3 ]);
    seen.connections
  in
  let path text = Scanf.sscanf text "GET /%s" Fun.id in
  Hunt_unit.check_eq "kept" ~expected:"1" ~got:(string_of_int @@ (again (fun _ text -> sized_ (path text))));
  Hunt_unit.check_eq "in chunks" ~expected:"1" ~got:(string_of_int @@ (again (fun _ text -> Some ("200\r\nTransfer-Encoding: chunked\r\n\r\n1\r\n" ^ path text ^ "\r\n0\r\n\r\n"))));
  Hunt_unit.check_eq "not one that is to be closed" ~expected:"3" ~got:(string_of_int @@ (again (fun _ text -> sized_ (path text) ~more:"Connection: close\r\n")));
  Hunt_unit.check_eq "nor one that says more than it was asked" ~expected:"3" ~got:(string_of_int @@ (again (fun _ text -> Option.map (fun answer -> answer ^ "HTTP/1.1 200 OK\r\n") (sized_ (path text)))));
  Hunt_unit.check_eq "one that the server has closed is made anew" ~expected:"3" ~got:(string_of_int @@ (again (fun n text -> if n = 1 then sized_ (path text) else None)));
  served_ (fun _ _ -> sized_ "ok") @@ fun ~net ~seen url ->
  ignore (request ~net url); ignore (request ~net url);
  Hunt_unit.check "nothing is kept that nobody has asked for" (seen.connections = 2 && List.for_all (fun text -> Hunt_unit.contains text "Connection: close") seen.asked)

let%test_unit "what may have been done is not done again [budget 500ms: real connections]" =
  let second ?headers meth =
    served_ (fun n _ -> if n = 1 then sized_ "ok" else None) @@ fun ~net ~seen url ->
    keeping @@ fun () ->
    ignore (request ~net url);
    let result = match request ~net ~meth ?headers ~body:"x" url with { status; _ } -> string_of_int status | exception Failure why -> why in
    (result, List.length seen.asked)
  in
  Hunt_unit.check "a PUT is" (second "PUT" = ("200", 3));
  Hunt_unit.check "so is a POST that says it does no harm" (second "POST" ~headers:[ ("Idempotency-Key", "7") ] = ("200", 3));
  let why, asked = second "POST" in
  Hunt_unit.check ("another is not: " ^ why) (asked = 2 && Hunt_unit.contains why "has ended the connection without an answer, and may have done")

let%test_unit "calls at the same time have a connection each, and share them later [budget 500ms: real connections]" =
  served_ (fun _ _ -> sized_ "ok") @@ fun ~net ~seen url ->
  keeping @@ fun () ->
  let five () = Eio.Fiber.all (List.init 5 (fun _ () -> ignore (request ~net url))) in
  five ();
  let first = seen.connections in
  five ();
  Hunt_unit.check (Printf.sprintf "%d, then %d" first seen.connections) (first <= 5 && seen.connections = first && List.length seen.asked = 10)

let%test_unit "a connection whose call was given up is not used again [budget 500ms: real connections]" =
  let answers _ text = if Hunt_unit.contains text "/slow" then Some "200 OK\r\nContent-Length: 5\r\n\r\nhe" else sized_ "fast" in
  served_ answers @@ fun ~net ~seen url ->
  keeping @@ fun () ->
  ignore (request ~net url);
  Eio.Fiber.first (fun () -> ignore (request ~net (url ^ "/slow"))) (fun () -> Eio_unix.sleep 0.03);
  Hunt_unit.check_eq "the next gets its own" ~expected:"fast" ~got:(request ~net url).body;
  Hunt_unit.check_eq "and of one that was not read to its end" ~expected:"he"
    ~got:(stream ~net (url ^ "/slow") (fun { body; _ } -> let piece = Cstruct.create 2 in ignore (Eio.Flow.single_read body piece); Cstruct.to_string piece));
  Hunt_unit.check_eq "too" ~expected:"fast" ~got:(request ~net url).body;
  Hunt_unit.check_eq "three of them" ~expected:"3" ~got:(string_of_int @@ seen.connections)

let%test_unit "what comes packed is unpacked, and no larger than it may be [budget 500ms: real connections]" =
  let text = String.concat "" (List.init 2000 (Printf.sprintf "line %d\n")) in
  let packed = Gzip.gzip text in
  let more = "Content-Encoding: gzip\r\n" in
  let get ?headers ?at_most ?(meth = "GET") packed =
    served_ (fun _ _ -> sized_ packed ~more) @@ fun ~net ~seen url ->
    match request ~net ?headers ?at_most ~meth url with
    | { body; headers; _ } -> (body, Headers.mem headers "content-encoding", Hunt_unit.contains (List.hd seen.asked) "Accept-Encoding: gzip")
    | exception Failure why -> (why, false, false)
  in
  let fails what words (why, _, _) = Hunt_unit.check (what ^ ": " ^ why) (Hunt_unit.contains why words) in
  (let got, a, b = get packed in Hunt_unit.check (Printf.sprintf "unpacked %d %b %b" (String.length got) a b) (got = text && (not a) && b));
  Hunt_unit.check "one behind the other" (get (packed ^ packed) = (text ^ text, false, true));
  Hunt_unit.check "nothing" (get "" = ("", true, true));
  Hunt_unit.check "as it is, for who has asked for it" (get packed ~headers:[ ("Accept-Encoding", "gzip, br") ] = (packed, true, true));
  fails "too large" "has an answer of more than 10000 bytes" (get packed ~at_most:10_000);
  fails "half of it" "sends its answer as gzip, which it is not: it ends in the middle" (get (String.sub packed 0 500));
  fails "none" "sends its answer as gzip, which it is not" (get "no gzip")

let%test_unit "a redirect is followed for who wants that [budget 500ms: real connections]" =
  let answers _ text =
    let leads status location = sized_ "gone" ~status ~more:("Location: " ^ location ^ "\r\n") in
    match Scanf.sscanf text "%s %s" (fun _ path -> path) with
    | "/a" -> leads "302 Found" "b/c"
    | "/b/c" -> leads "307 Temporary Redirect" "../end"
    | "/kept" -> leads "308 Permanent Redirect" "/end"
    | "/loop" -> leads "302 Found" "/loop"
    | _ -> sized_ "end"
  in
  served_ answers @@ fun ~net ~seen url ->
  let ask ?redirects ?meth ?body path =
    seen.asked <- [];
    let url = url ^ path in
    let headers = [ ("Authorization", "secret"); ("Content-Type", "a/b") ] in
    match request ~net ?redirects ?meth ~headers ?body url with
    | { status; _ } -> (status, List.rev seen.asked)
    | exception Failure why -> Hunt_unit.check why (Hunt_unit.contains why "leads on for more than 3 times"); (0, seen.asked)
  in
  let firsts asked = List.map (fun text -> Scanf.sscanf text "%s %s" (fun meth path -> meth ^ " " ^ path)) asked in
  Hunt_unit.check "not by itself" (fst (ask "/a") = 302);
  let status, asked = ask ~redirects:5 "/a" in
  Hunt_unit.check "to its end" (status = 200 && firsts asked = [ "GET /a"; "GET /b/c"; "GET /end" ] && List.for_all (fun text -> Hunt_unit.contains text "secret") asked);
  let _, asked = ask ~redirects:5 ~meth:"POST" ~body:"text" "/a" in
  Hunt_unit.check "a form that was taken is read with GET" (firsts asked = [ "POST /a"; "GET /b/c"; "GET /end" ] && not (Hunt_unit.contains (List.nth asked 1) "text"));
  let _, asked = ask ~redirects:5 ~meth:"POST" ~body:"text" "/kept" in
  Hunt_unit.check "or sent again, when that is said" (firsts asked = [ "POST /kept"; "POST /end" ] && Hunt_unit.contains (List.nth asked 1) "text");
  Hunt_unit.check "not for ever" (List.length (snd (ask ~redirects:3 "/loop")) = 4)

let%test_unit "what is for one server does not go to another [budget 500ms: real connections]" =
  served_ (fun _ _ -> sized_ "end") @@ fun ~net ~seen:other there ->
  Eio.Switch.run @@ fun sw ->
  let socket = Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:5 (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, port) -> port | `Unix _ -> assert false in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.accept_fork ~sw socket ~on_error:ignore (fun flow _ ->
          ignore (Eio.Flow.single_read flow (Cstruct.create 4096));
          Eio.Flow.copy_string (Printf.sprintf "HTTP/1.1 302 Found\r\nLocation: %s/x\r\nContent-Length: 0\r\n\r\n" there) flow);
      `Stop_daemon);
  let headers = [ ("authorization", "secret"); ("Cookie", "secret"); ("Host", "secret"); ("X-Id", "7") ] in
  Hunt_unit.check "it leads there" ((request ~net ~redirects:1 ~headers (Printf.sprintf "http://127.0.0.1:%d/" port)).body = "end");
  let asked = List.hd other.asked in
  Hunt_unit.check asked (Hunt_unit.contains asked "X-Id: 7" && not (Hunt_unit.contains asked "secret"))

let%test_unit "large bodies go through, either way, as they are read [budget 1s: forty megabytes]" =
  let many = 20_000_000 in
  let source () = let left = ref many in Body.from (fun into -> if !left = 0 then raise End_of_file; let n = min !left (Cstruct.length into) in left := !left - n; n) in
  let count body = let piece = Cstruct.create 65536 in let rec go n = match Eio.Flow.single_read body piece with some -> go (n + some) | exception End_of_file -> n in go 0 in
  let serves flow =
    let r = Eio.Buf_read.of_flow ~max_size:1_000_000 flow in
    while Eio.Buf_read.line r <> "" do () done;
    ignore (Eio.Buf_read.take 1000 r);
    (* the answer begins before all of the question has come *)
    Eio.Flow.copy_string (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n" many) flow;
    Eio.Fiber.both (fun () -> Eio.Flow.copy (source ()) flow) (fun () -> ignore (count (Eio.Buf_read.as_flow r :> Body.source)))
  in
  Wire.run serves @@ fun ~net ~port ->
  let before = Gc.minor_words () in
  let came = stream ~net ~meth:"POST" ~body:(Source { length = Some many; source = source () }) (Printf.sprintf "http://127.0.0.1:%d/" port) (fun { body; _ } -> count body) in
  Hunt_unit.check "all of it" (came = many);
  Hunt_unit.check "little memory" (Gc.minor_words () -. before < 20_000_000.)

let%test_unit "what goes wrong while it is sent or read comes out as it is [budget 500ms: real connections]" =
  served_ (fun _ _ -> sized_ "ok") @@ fun ~net ~seen:_ url ->
  let broken = Body.from (fun _ -> failwith "no such file") in
  Hunt_unit.check_raises "what is sent" (fun e -> e = Failure "no such file") (fun () -> ignore (stream ~net ~meth:"POST" ~body:(Source { length = None; source = broken }) url ignore));
  Hunt_unit.check_raises "who reads" (fun e -> e = Exit) (fun () -> stream ~net url (fun _ -> raise Exit))

let%test_unit "one with TLS is kept as well, for whoever trusts the same [budget 1s: real handshakes]" =
  let connections = ref 0 in
  let https = Https.from (let own = Tls_termination.self_signed ~hosts:[ "localhost" ] () in fun _ -> Some own) in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let door = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:5 net (`Tcp (Support.loopback, 0)) in
  let port = match Eio.Net.listening_addr door with `Tcp (_, port) -> port | `Unix _ -> 0 in
  let dispatch = Support.dispatch env (Endpoint.make ~name:"t" () |> Endpoint.get "/" (fun c -> Conn.text c "ok")) in
  let serve flow from = incr connections; Connection.serve dispatch ~https flow from in
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do Eio.Net.accept_fork ~sw door ~on_error:ignore serve done; `Stop_daemon);
  let trusting ?ip:_ ~host:_ _ = Ok None and also ?ip:_ ~host:_ _ = Ok None in
  let get authenticator = Hunt_unit.check "ok" ((request ~net ~authenticator (Printf.sprintf "https://localhost:%d/" port)).body = "ok") in
  keeping (fun () -> get trusting; get trusting; get trusting; get also; get trusting);
  Hunt_unit.check (Printf.sprintf "%d connections" !connections) (!connections = 2)

(* ---- websockets ---- *)

let paw_ endpoint use =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let door = Eio.Net.listen ~sw ~reuse_addr:true ~backlog:5 net (`Tcp (Support.loopback, 0)) in
  let port = match Eio.Net.listening_addr door with `Tcp (_, port) -> port | `Unix _ -> 0 in
  let dispatch = Support.dispatch env endpoint in
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do Eio.Net.accept_fork ~sw door ~on_error:ignore (Connection.serve dispatch) done; `Stop_daemon);
  use ~net ~clock:(Eio.Stdenv.clock env) (Printf.sprintf "ws://127.0.0.1:%d" port)

let%test_unit "a websocket from here to a server [budget 500ms: real connections]" =
  let echo (ch : Ws_channel.t) =
    ch.on_text <- (fun text -> if text = "bye" then ch.close ~code:4001 ~reason:"as you like" () else ch.send text);
    ch.on_binary <- ch.send_binary
  in
  paw_ (Endpoint.make ~name:"t" () |> Endpoint.use (Websocket.make "/echo" ~protocols:[ "b" ] echo)) @@ fun ~net ~clock url ->
  let long = String.concat "" (List.init 20_000 (Printf.sprintf "%d ")) in
  let heard = ref [] and spoken = ref None in
  let talk (ws : Ws_channel.t) =
    spoken := ws.protocol;
    ws.on_text <- (fun text -> heard := text :: !heard; if text = long then ws.send "bye");
    ws.on_binary <- (fun bytes -> heard := bytes :: !heard; ws.send long);
    ws.send "hare";
    ws.send_binary "\xff\x00"
  in
  let why = websocket ~net ~clock ~protocols:[ "a"; "b" ] (url ^ "/echo") talk in
  Hunt_unit.check (Printf.sprintf "closed by the other side: %d %s" (fst why) (snd why)) (why = (4001, "as you like"));
  Hunt_unit.check "each came back" (List.rev !heard = [ "hare"; "\xff\x00"; long ] && !spoken = Some "b");
  Hunt_unit.check "closed by this one" (websocket ~net ~clock (url ^ "/echo") (fun ws -> ws.on_text <- (fun _ -> ws.close ~code:4002 ()); ws.send "x") = (4002, ""));
  Hunt_unit.check_raises "what a callback raises comes out" (( = ) Exit) (fun () ->
      ignore (websocket ~net ~clock (url ^ "/echo") (fun ws -> ws.on_text <- (fun _ -> raise Exit); ws.send "x")));
  Hunt_unit.check_raises "what is no websocket" (function Failure why -> Hunt_unit.contains why "takes no websocket here: it answers with 404" | _ -> false) (fun () ->
      ignore (websocket ~net ~clock (url ^ "/none") ignore))

let%test_unit "a server that does not keep to what a websocket is [budget 500ms: real connections]" =
  let against ?(sum = Ws.accept_key) ?(more = "") says =
    let serves flow =
      let r = Eio.Buf_read.of_flow ~max_size:100_000 flow in
      let rec key found = match Eio.Buf_read.line r with "" -> found | line -> key (Option.value (Scanf.sscanf_opt line "Sec-WebSocket-Key: %s" Fun.id) ~default:found) in
      Eio.Flow.copy_string (Printf.sprintf "HTTP/1.1 101 Switching Protocols\r\nSec-WebSocket-Accept: %s\r\n%s\r\n%s" (sum (key "")) more says) flow
    in
    Wire.run_with_clock serves @@ fun ~clock ~net ~port ->
    let heard = ref "" in
    match websocket ~net ~clock (Printf.sprintf "ws://127.0.0.1:%d/" port) (fun ws -> ws.on_text <- (fun text -> heard := !heard ^ text)) with
    | code, _ -> Printf.sprintf "%s %d" !heard code
    | exception Failure why -> why
  in
  let is what words got = Hunt_unit.check (what ^ ": " ^ got) (Hunt_unit.contains got words) in
  is "what comes with its first answer is heard, and then it is gone" "hare 1006" (against "\x81\x04hare");
  is "it is closed" "hare 1000" (against "\x81\x04hare\x88\x02\x03\xe8");
  is "a mask, which only a client has" " 1002" (against "\x81\x84abcdhare");
  is "packed, and nobody has said so" " 1002" (against "\xc1\x04hare");
  is "another key" "answers another websocket than this one" (against ~sum:(fun _ -> Ws.accept_key "x") "");
  is "a protocol that was not asked for" {|speaks "chat", which it was not asked for|} (against ~more:"Sec-WebSocket-Protocol: chat\r\n" "");
  is "a window that it does not begin anew" "wants the websocket with permessage-deflate, which it was not asked for" (against ~more:"Sec-WebSocket-Extensions: permessage-deflate\r\n" "")
