(* Ws_connection. *)
open Ws_connection

(* [connect ()] is the browser's end of a new connection, and the promise that the server is done with it *)
let serving_ ?ping_every ?(compressed = `No) ?(failed = ignore) ?protocol ?max_message setup test =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun outer ->
  let connect () =
    let server, browser = Eio_unix.Net.socketpair_stream ~sw:outer () in
    let over, tell_over = Eio.Promise.create () in
    Eio.Fiber.fork_daemon ~sw:outer (fun () ->
        (try
           Eio.Switch.run @@ fun sw ->
           ignore @@ Peer.with_ ~patience:Patience.none server @@ fun peer ->
           Eio.Buf_write.with_flow (Peer.flow peer) @@ fun w ->
           let r = Eio.Buf_read.of_flow (Peer.flow peer) ~max_size:max_int in
           serve ~sw ~clock ~came:(fun () -> Peer.came peer) ?ping_every ?protocol ?max_message ~compressed ~failed:(fun e _ -> failed e) r w setup;
           Poller.Over
         with Peer.Gone -> ());
        Eio.Resource.close server;
        Eio.Promise.resolve tell_over ();
        `Stop_daemon);
    (browser, over)
  in
  Eio.Time.with_timeout_exn clock 10. (fun () -> test ~clock connect)

let mask_ = "\x12\x34\x56\x78"

let say_ ?(fin = true) ?(rsv1 = false) ?(opcode = Ws.Text) browser payload =
  let w = Eio.Buf_write.create 1024 in
  Ws.write_frame ~mask:mask_ w { Ws.fin; rsv1; opcode; payload };
  Eio.Flow.copy_string (Eio.Buf_write.serialize_to_string w) browser

let ears_ browser = Eio.Buf_read.of_flow browser ~max_size:max_int

(* the server's next frame: its first byte, and its payload *)
let hear_ r =
  let first = Eio.Buf_read.uint8 r in
  let size = match Eio.Buf_read.uint8 r with 126 -> Eio.Buf_read.BE.uint16 r | 127 -> Int64.to_int (Eio.Buf_read.BE.uint64 r) | n -> n in
  (first, Eio.Buf_read.take size r)

let text_ payload = (0x81, payload)
let ping_ = (0x89, "")
let closed_ code = (0x88, (Ws.close_frame code).payload)

let%test_unit "a message goes to the app and its answer back; a websocket that is closed or breaks off is over at once, and the app hears of it once" =
  let ended = ref 0 in
  serving_ (fun ch -> ch.on_text <- (fun text -> ch.send ("echo " ^ text)); ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears_ browser in
      say_ browser "one";
      Hunt_unit.check "the answer" (hear_ r = text_ "echo one");
      say_ browser ~opcode:Close "\003\232";
      Hunt_unit.check "the close is answered" (hear_ r = closed_ 1000);
      Eio.Promise.await over;
      let browser, over = connect () in
      Eio.Resource.close browser;
      Eio.Promise.await over);
  Hunt_unit.check "ends that the app has heard of" (!ended = 2)

let%test_unit "who tells many of something does not wait for one that never reads: the others hear all of it, and that one is closed once it is too far behind [budget 1000ms: 40 MB through sockets]" =
  let channels = ref [] and gone = ref 0 in
  serving_ (fun ch -> channels := ch :: !channels; ch.on_close <- (fun () -> incr gone)) (fun ~clock:_ connect ->
      let _deaf, over = connect () in
      Eio.Fiber.yield ();
      let others = List.init 2 (fun _ -> ears_ (fst (connect ()))) in
      Eio.Fiber.yield ();
      let text = String.make 4096 'x' in
      let tell n = for _ = 1 to n do List.iter (fun (ch : Ws_channel.t) -> ch.send text) !channels; Eio.Fiber.yield () done in
      let hear n = Eio.Fiber.all (List.map (fun r () -> for _ = 1 to n do Hunt_unit.check "heard" (hear_ r = text_ text) done) others) in
      Hunt_unit.check "connected" (List.length !channels = 3);
      Eio.Fiber.both (fun () -> tell 2000) (fun () -> hear 2000);
      Hunt_unit.check "8 MB behind, and still there" (not (Eio.Promise.is_resolved over) && !gone = 0);
      Eio.Fiber.both (fun () -> tell 3000) (fun () -> hear 3000);
      Hunt_unit.check "more than 16 MB, and its subscriptions are over" (!gone = 1))

let%test_unit "a client that vanished without a word is found out; one that answers pings stays [budget 1000ms: waits for the silent looks]" =
  let ended = ref 0 in
  serving_ ~ping_every:0.01 (fun ch -> ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let there, there_over = connect () and _vanished, over = connect () in
      let r = ears_ there in
      let rec answer n = if n > 0 then begin Hunt_unit.check "asked" (hear_ r = ping_); say_ there ~opcode:Pong ""; answer (n - 1) end in
      Eio.Fiber.first (fun () -> Eio.Promise.await over) (fun () -> answer max_int);
      Hunt_unit.check "only the silent one is gone" (!ended = 1 && not (Eio.Promise.is_resolved there_over));
      Eio.Promise.await there_over)

let%test_unit "whoever may not stay is closed, and one of whom that cannot be said, too [budget 1000ms: waits for a few looks]" =
  let ended = ref 0 and failures = ref 0 and looks = ref 0 in
  let may_stay = ref (fun () -> incr looks; true) in
  let setup (ch : Ws_channel.t) = ch.may_stay <- (fun () -> !may_stay ()); ch.on_close <- (fun () -> incr ended) in
  serving_ ~ping_every:0.01 ~failed:(fun _ -> incr failures) setup (fun ~clock:_ connect ->
      let ends_with code =
        let browser, over = connect () in
        let r = ears_ browser in
        let rec frame () = match hear_ r with first, _ when first = fst ping_ -> say_ browser ~opcode:Pong ""; frame () | other -> other in
        Hunt_unit.check_eq "how it is closed" ~expected:(closed_ code) ~got:(frame ());
        Eio.Promise.await over
      in
      may_stay := (fun () -> incr looks; !looks < 3);
      ends_with 1008;
      may_stay := (fun () -> failwith "the database is away");
      ends_with 1011);
  Hunt_unit.check "asked again and again, and closed once" (!looks = 3 && !ended = 2 && !failures = 1)

let%test_unit "what a client has asked for is as long as it has to be, and takes the time it takes [budget 1000ms: 40 MB through a socket, waits]" =
  let clock_ = ref None in
  let answer (ch : Ws_channel.t) = function
    | "much" -> for _ = 1 to 5 do ch.send (String.make (8 * 1024 * 1024) 'x') done
    | _ -> Eio.Time.sleep (Option.get !clock_) 0.1; ch.send "late"
  in
  serving_ ~ping_every:0.01 (fun ch -> ch.on_text <- answer ch) (fun ~clock connect ->
      clock_ := Some clock;
      let browser, over = connect () in
      let r = ears_ browser in
      let rec text () = match hear_ r with first, payload when first = 0x81 -> payload | _ -> text () in
      say_ browser "much";
      for _ = 1 to 5 do Eio.Time.sleep clock 0.015; Hunt_unit.check "a piece" (String.length (text ()) = 8 * 1024 * 1024) done;
      say_ browser "slow";
      Hunt_unit.check "an answer that takes longer than silence may last" (text () = "late");
      Hunt_unit.check "still there" (not (Eio.Promise.is_resolved over)))

let%test_unit "a client that pings and does not read is not read either, until it does [budget 1000ms: waits until nothing goes on]" =
  serving_ ignore (fun ~clock connect ->
      let browser, _ = connect () in
      (* 40 MB: Linux has room for some of them on the way, and for as many answers *)
      let pings = 300_000 and sent = ref 0 and payload = String.make 125 'p' in
      let thousand =
        let w = Eio.Buf_write.create 200_000 in
        for _ = 1 to 1000 do Ws.write_frame ~mask:mask_ w (frame ~payload Ping) done;
        Eio.Buf_write.serialize_to_string w
      in
      let rec still before = Eio.Time.sleep clock 0.05; if !sent > before then still !sent in
      Eio.Fiber.both
        (fun () -> while !sent < pings do Eio.Flow.copy_string thousand browser; sent := !sent + 1000 done)
        (fun () ->
          still (-1);
          Hunt_unit.check (Printf.sprintf "it has to stop, and %d were taken" !sent) (!sent < pings);
          let r = ears_ browser in
          for _ = 1 to pings do Hunt_unit.check "each is answered" (hear_ r = (0x8a, payload)) done))

let%test_unit "flush waits until the client has taken all, or is gone" =
  let steps = ref [] in
  let step s = steps := s :: !steps in
  serving_ (fun ch -> ch.on_text <- (fun _ -> ch.send (String.make 4_000_000 'x'); step "sent"; ch.flush (); step "taken")) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears_ browser in
      say_ browser "one";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it waits" (!steps = [ "sent" ]);
      ignore (hear_ r);
      say_ browser "two";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it has gone on" (!steps = [ "sent"; "taken"; "sent" ]))

let%test_unit "what the app's callback raises is told, and closes the websocket with 1011" =
  let told = ref [] in
  serving_ ~failed:(fun e -> told := e :: !told) (fun ch -> ch.on_text <- (fun _ -> failwith "no such room")) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say_ browser "one";
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1011);
      Eio.Promise.await over);
  Hunt_unit.check "told" (!told = [ Failure "no such room" ])

let%test_unit "a text that is no UTF-8 closes the connection (1007) and never reaches the app; binary data does" =
  let got = ref [] in
  serving_ (fun ch -> ch.on_text <- (fun text -> got := text :: !got); ch.on_binary <- (fun bytes -> got := bytes :: !got)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say_ browser "Gr\xc3\xbc\xc3\x9fe";
      say_ browser ~opcode:Binary "\xff\x00";
      say_ browser "a letter cut in half: \xc3";
      say_ browser "after";
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "what the app got" (!got = [ "\xff\x00"; "Grüße" ])

let%test_unit "compressed: a corrupt message closes the connection (1007) and never reaches the app" =
  let got = ref [] in
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun text -> got := text :: !got; ch.send text)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears_ browser in
      say_ browser ~rsv1:true (Deflate.compress "hello");
      Hunt_unit.check "what is small comes as it is" (hear_ r = text_ "hello");
      say_ browser ~rsv1:true "\xff\xff\xff";
      say_ browser ~rsv1:true (Deflate.compress "after");
      Hunt_unit.check "closed" (hear_ r = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "only the good one" (!got = [ "hello" ])

let%test_unit "compressed: what goes out in one go is one text, for each client by itself" =
  let texts = List.init 40 (Printf.sprintf "document %d of a page, which looks like all the others of it") in
  let size = List.fold_left (fun sum text -> sum + String.length text) 0 texts in
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send texts)) (fun ~clock:_ connect ->
      let clients = List.init 2 (fun _ -> let browser, _ = connect () in (browser, ears_ browser, Support.inflater ())) in
      for _ = 1 to 3 do
        List.iter (fun (browser, _, _) -> say_ browser "a page, please") clients;
        List.iter (fun (_, r, inflate) ->
            let frames = List.map (fun _ -> hear_ r) texts in
            Hunt_unit.check "all are compressed" (List.for_all (fun (first, _) -> first = 0xc1) frames);
            Hunt_unit.check "and come out" (List.map (fun (_, payload) -> inflate payload) frames = texts);
            Hunt_unit.check "much smaller" (5 * List.fold_left (fun sum (_, payload) -> sum + String.length payload) 0 frames < size))
          clients
      done)

let%test_unit "compressed: for a client that keeps nothing each message is one by itself" =
  let long = String.concat " " (List.init 400 string_of_int) in
  serving_ ~compressed:`Each (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send [ long; "short"; long ])) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears_ browser in
      say_ browser "go";
      let alone () = match hear_ r with first, payload -> first = 0xc1 && Deflate.decompress payload = long in
      Hunt_unit.check "the first" (alone ());
      Hunt_unit.check "a short one" (hear_ r = text_ "short");
      Hunt_unit.check "the last" (alone ()))

let%test_unit "compressed: an inflate bomb closes with 1009 and is never materialised for the app [budget 400ms: deflates then inflates 16 MB of zeros]" =
  let bomb = Deflate.compress (String.make (Ws.max_message_size + 1) '\000') and got = ref 0 in
  Hunt_unit.check "a small one" (String.length bomb < 128 * 1024);
  serving_ ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> incr got)) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      say_ browser ~rsv1:true bomb;
      Hunt_unit.check "closed" (hear_ (ears_ browser) = closed_ 1009));
  Hunt_unit.check "messages" (!got = 0)

let%test_unit "the app closes it once all is said, and hears no more" =
  let got = ref [] and channel = ref None in
  let setup (ch : Ws_channel.t) =
    channel := Some ch;
    ch.on_text <- (fun text -> got := text :: !got; ch.send "one"; ch.send_binary "\255"; ch.close ~code:4001 ~reason:"enough" (); ch.close (); ch.send "never said")
  in
  serving_ setup (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears_ browser in
      say_ browser "go";
      let first = hear_ r in
      let second = hear_ r in
      Hunt_unit.check "what was said before" (first = text_ "one" && second = (0x82, "\255"));
      Hunt_unit.check "the end" (hear_ r = (0x88, (Ws.close_frame ~reason:"enough" 4001).payload));
      say_ browser "too late";
      Hunt_unit.check "it waits for the answer" (not (Eio.Promise.is_resolved over));
      say_ browser ~opcode:Close (Ws.close_frame 4001).payload;
      Eio.Promise.await over;
      Hunt_unit.check "nothing after it" (Eio.Buf_read.at_end_of_input r));
  Hunt_unit.check "heard" (!got = [ "go" ] && (Option.get !channel).closed = Some (4001, "enough"))

let%test_unit "why it was closed" =
  let why = ref None in
  let setup (ch : Ws_channel.t) = ch.on_close <- (fun () -> why := ch.closed) in
  serving_ setup (fun ~clock:_ connect ->
      let ends what end_ ~answer ~expected =
        let browser, over = connect () in
        end_ browser;
        (match answer with Some answer -> Hunt_unit.check (what ^ ": the answer") (hear_ (ears_ browser) = answer) | None -> Eio.Resource.close browser);
        Eio.Promise.await over;
        Hunt_unit.check what (!why = Some expected)
      in
      ends "as it says" (fun b -> say_ b ~opcode:Close (Ws.close_frame ~reason:"goodbye" 4000).payload) ~answer:(Some (closed_ 4000)) ~expected:(4000, "goodbye");
      ends "nothing said" (fun b -> say_ b ~opcode:Close "") ~answer:(Some (0x88, "")) ~expected:(1005, "");
      ends "gone" ignore ~answer:None ~expected:(1006, "");
      ends "a code that nobody says" (fun b -> say_ b ~opcode:Close (Ws.close_frame 1006).payload) ~answer:(Some (closed_ 1002)) ~expected:(1002, "");
      ends "bytes, and the app reads none" (fun b -> say_ b ~opcode:Binary "\255"; say_ b ~opcode:Close (Ws.close_frame 1000).payload)
        ~answer:(Some (0x88, (Ws.close_frame ~reason:"only texts are read here" 1003).payload)) ~expected:(1003, "only texts are read here"))

let%test_unit "a message in parts is one, and what is none ends the websocket" =
  let got = ref [] in
  serving_ ~max_message:10 (fun ch -> ch.on_text <- (fun text -> got := text :: !got)) (fun ~clock:_ connect ->
      let ends what code says =
        let browser, over = connect () in
        List.iter (fun (fin, rsv1, opcode, payload) -> say_ browser ~fin ~rsv1 ~opcode payload) says;
        Hunt_unit.check what (hear_ (ears_ browser) = closed_ code);
        Eio.Promise.await over
      in
      ends "in parts, with a pong between" 1000 [ (false, false, Text, "ha"); (true, false, Pong, ""); (false, false, Continuation, "r"); (true, false, Continuation, "e"); (true, false, Close, "\003\232") ];
      ends "another before the end" 1002 [ (false, false, Text, "a"); (true, false, Text, "b") ];
      ends "the end of nothing" 1002 [ (true, false, Continuation, "b") ];
      ends "compressed, without having agreed on it" 1002 [ (true, true, Text, "b") ];
      ends "too large" 1009 [ (true, false, Text, "12345678901") ];
      ends "too large, in parts" 1009 [ (false, false, Text, "123456"); (false, false, Continuation, "78901") ]);
  Hunt_unit.check "got" (!got = [ "hare" ])
