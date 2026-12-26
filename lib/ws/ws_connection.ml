(* One live websocket, on the server's side or on the client's. The fiber that serves it reads. Beside it one fiber writes what waits in the outbox,
   and one looks whether the other side is still there. Whichever way the reading ends, the other two end with it, so that a
   closed websocket leaves nothing behind.

   Sending never waits. Whoever tells many of a change, which is the fiber that has made it, must not be held up by one of them
   that reads slowly or not at all: a laptop that sleeps, a bad network, somebody who means harm. Who falls too far behind is
   closed instead. A browser connects again and asks for what it lacks, and what it has asked for may be as long as it has to be. *)

(* so many bytes may wait beyond what the client has asked for itself *)
let most_behind = 16 * 1024 * 1024

(* the next message is read once less than this waits, so that nobody asks for more and more and takes nothing of it *)
let room = 1024 * 1024

(* what waits goes out in pieces of about this size, and not each frame by itself *)
let piece = 64 * 1024

(* less than this goes as it is: it has room in one packet, and the smallest would only grow *)
let worthwhile = 1024

(* so many looks without a sign of life, and the other side is gone *)
let patience = 4

(* how long the last frames may take, in seconds *)
let farewell = 10.

let frame ?(payload = "") opcode = { Ws.fin = true; rsv1 = false; opcode; payload }

(* what a frame that waits takes in memory, for an empty one is not nothing: a client can ask for millions of them with its pings *)
let weight (frame : Ws.frame) = 100 + String.length frame.payload

let serve ~sw ~clock ~came ?(ping_every = 30.) ?mask ?leaving ?protocol ?(max_message = Ws.max_message_size) ~compressed ~failed (r : Eio.Buf_read.t) (w : Eio.Buf_write.t) (setup : Ws_channel.t -> unit) =
  let write_frame frame = Ws.write_frame w frame ?mask:(Option.map (fun mask -> mask ()) mask) in
  let outbox : Ws.frame Eio.Stream.t = Eio.Stream.create max_int and over = Atomic.make false in
  let taken = Eio.Condition.create () in
  (* nothing is too much while the client's own message is answered *)
  let waiting = Atomic.make 0 and allowed = Atomic.make max_int in
  let answered () = Atomic.set allowed (Atomic.get waiting + most_behind) in
  let interrupted, interrupt = Eio.Promise.create () in
  let is_closing = Atomic.make false (* by the app: nothing more goes out *) and said = ref false (* the last frame has gone out *) in
  let post (frame : Ws.frame) =
    if not (Atomic.get over) then begin
      Eio.Stream.add outbox frame;
      if Atomic.fetch_and_add waiting (weight frame) > Atomic.get allowed then ignore (Eio.Promise.try_resolve interrupt `Too_slow)
    end
  in
  let until_waiting_at_most size = Eio.Condition.loop_no_mutex taken (fun () -> if Atomic.get waiting <= size || Atomic.get over then Some () else None) in
  let send opcode payload = if not (Atomic.get is_closing) then post (frame opcode ~payload) in
  let closed_by_app = ref (1000, "") in
  let close ?(code = 1000) ?(reason = "") () =
    if not (Ws.may_be_said code) then invalid_arg (Printf.sprintf "A websocket cannot be closed with %d: an app has 1000, and 4000 to 4999" code);
    if not (Atomic.exchange is_closing true) then begin
      closed_by_app := (code, reason);
      post (Ws.close_frame ~reason code)
    end
  in
  let looks : unit Eio.Stream.t = Eio.Stream.create max_int and is_asked = Atomic.make false in
  let look () = if not (Atomic.get over || Atomic.exchange is_asked true) then Eio.Stream.add looks () in
  let ws = Ws_channel.make ?protocol ~send_binary:(send Binary) ~flush:(fun () -> until_waiting_at_most 0) ~look ~close (send Text) in

  (* What goes out in one go is compressed as one text. Nothing waits in here, so nobody else uses the deflater meanwhile. *)
  let put frame =
    let together = compressed = `Together && Atomic.get waiting >= worthwhile in
    let rec put size ~first (frame : Ws.frame) =
      let pack = (frame.opcode = Text || frame.opcode = Binary) && (together || (compressed = `Each && String.length frame.payload >= worthwhile)) in
      (* nothing that follows may refer to one that goes alone, so it can be the same for all who get it *)
      let alone = pack && first && (compressed = `Each || Eio.Stream.is_empty outbox) in
      let packed payload = if alone then Deflate.once payload else Deflate.compress ~first payload in
      write_frame (if pack then { frame with rsv1 = true; payload = packed frame.payload } else frame);
      let size = size + weight frame and first = first && (alone || not (pack && together)) in
      if frame.opcode = Close then said := true;
      match if size < piece && not !said then Eio.Stream.take_nonblocking outbox else None with Some frame -> put size ~first frame | None -> size
    in
    put 0 ~first:true frame
  in
  let rec write () =
    let frame = Eio.Stream.take outbox in
    if not (Atomic.get over) then begin
      let size = put frame in
      Eio.Buf_write.flush w;
      ignore (Atomic.fetch_and_add waiting (-size));
      Eio.Condition.broadcast taken;
      if !said then ignore (Eio.Promise.try_resolve interrupt `Said) else write ()
    end
  in

  (* It is there if something has come from it, or if its own message is still being answered: nobody reads what it sends then. While
     something is on its way to it, [Peer] sees whether it goes on, and it could not say anything before it has that. *)
  let ask going_on =
    match ws.may_stay () with
    | true -> going_on ()
    | false -> `Close 1008 (* Policy Violation *)
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> failed e (Printexc.get_raw_backtrace ()); `Close 1011
  in
  let rec watch ?next ~silent ~before () =
    let next = match next with Some at -> at | None -> Eio.Time.now clock +. ping_every in
    let heard () = Eio.Fiber.first (fun () -> Eio.Promise.await interrupted) (fun () -> Eio.Stream.take looks; `Look) in
    match Eio.Time.with_timeout clock (Float.max 0. (next -. Eio.Time.now clock)) (fun () -> Ok (heard ())) with
    | Ok `Too_slow -> `Close 1013 (* Try Again Later *)
    | Ok `Said -> Eio.Time.sleep clock farewell; `Gone (* it should have answered by now *)
    (* whoever calls while the question is asked wants another one *)
    | Ok `Look -> Atomic.set is_asked false; ask (watch ~next ~silent ~before)
    | Error `Timeout ->
      let now = came () and is_busy = Eio.Buf_write.pending_bytes w > 0 in
      let silent = if now <> before || is_busy || Atomic.get allowed = max_int then 0 else silent + 1 in
      if silent = patience then `Gone
      else ask (fun () -> if not is_busy then post (frame Ping); watch ~silent ~before:now ())
  in

  let next () =
    if Atomic.get waiting > room then until_waiting_at_most room;
    match Ws.read_frame r ~is_masked:(mask = None) ~at_most:max_message with frame -> frame | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception _ -> Ws.Eof
  in
  (* A complete message goes to the app. A compressed one inflates under the message limit (a bomb: 1009, Message Too Big); a
     corrupt one fails the connection (RFC 7692 §8: 1007) and does not reach the app as raw bytes. Nor does a text that is no
     UTF-8 (RFC 6455 §8.1): sent on to others, it would end their connections. *)
  let rec deliver kind ~rsv1 payload =
    match if rsv1 then Deflate.decompress ~at_most:max_message payload else payload with
    | exception Flate.Too_large -> `Close 1009
    | exception Failure _ -> `Close 1007
    | text when kind = Ws.Text && not (String.is_valid_utf_8 text) -> `Close 1007
    | _ when Atomic.get is_closing -> read None
    | text -> (
      Atomic.set allowed max_int;
      match if kind = Ws.Text then ws.on_text text else ws.on_binary text with
      | () -> answered (); read None
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> failed e (Printexc.get_raw_backtrace ()); `Close 1011)
  (* [part] is the message whose fragments are coming in; control frames may come between them *)
  and read part =
    match (next (), part) with
    | Ws.Eof, _ -> `Gone
    | Wrong code, _ -> `Close code
    | Frame { opcode = Close; payload; _ }, _ -> ( match Ws.why_closed payload with Ok why -> `Closed why | Error code -> `Close code)
    | Frame { opcode = Ping; payload; _ }, _ -> post (frame Pong ~payload); read part
    | Frame { opcode = Pong; _ }, _ -> read part
    | Frame { opcode = Text | Binary; rsv1 = true; _ }, None when compressed = `No -> `Close 1002
    | Frame { opcode = (Text | Binary) as kind; fin; rsv1; payload }, None ->
      if fin then deliver kind ~rsv1 payload
      else begin
        let buf = Buffer.create (2 * String.length payload) in
        Buffer.add_string buf payload;
        read (Some (kind, rsv1, buf))
      end
    | Frame { opcode = Continuation; fin; rsv1 = false; payload }, Some (kind, rsv1, buf) ->
      if Buffer.length buf + String.length payload > max_message then `Close 1009
      else begin
        Buffer.add_string buf payload;
        if fin then deliver kind ~rsv1 (Buffer.contents buf) else read part
      end
    | Frame { opcode = Text | Binary | Continuation | Other _; _ }, _ -> `Close 1002
  in

  setup ws;
  answered ();
  Eio.Fiber.fork_daemon ~sw (fun () -> (try write () with Eio.Buf_write.Flush_aborted -> ()); `Stop_daemon);
  (* Whatever ends it, what waits is dropped, and the app hears of it once. What it does then is not cancelled halfway:
     subscriptions end there. *)
  let why = ref (1006, "") in
  let ended () =
    Atomic.set over true;
    ws.closed <- Some !why;
    while Option.is_some (Eio.Stream.take_nonblocking outbox) do () done;
    Eio.Condition.broadcast taken;
    try Eio.Cancel.protect ws.on_close with e -> failed e (Printexc.get_raw_backtrace ())
  in
  let last =
    Fun.protect ~finally:ended @@ fun () ->
    let going_away leaving () = Eio.Promise.await leaving; `Close 1001 in
    let last = Eio.Fiber.any ((fun () -> read None) :: watch ~silent:0 ~before:(came ()) :: Option.to_list (Option.map going_away leaving)) in
    why := if Atomic.get is_closing then !closed_by_app else (match last with `Gone -> (1006, "") | `Close code -> (code, "") | `Closed why -> why);
    last
  in
  let heard_of_it =
    match last with
    | `Gone -> false
    | (`Close _ | `Closed _) when !said -> true
    | (`Close code | `Closed (code, _)) ->
      write_frame (if code = 1005 then frame Close else Ws.close_frame code);
      Eio.Time.with_timeout clock farewell (fun () -> Ok (Eio.Buf_write.flush w)) = Ok ()
  in
  if not heard_of_it then begin
    (* what the other side does not take would hold the connection for as long as it likes, unless the switch fails *)
    Eio.Switch.fail sw Peer.Gone;
    Eio.Fiber.check ()
  end

(* [connect ()] is the browser's end of a new connection, and the promise that the server is done with it *)
let%fixture serving ?ping_every ?(compressed = `No) ?(failed = ignore) ?protocol ?max_message setup test =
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

let%fixture mask = "\x12\x34\x56\x78"

let%fixture say ?(fin = true) ?(rsv1 = false) ?(opcode = Ws.Text) browser payload =
  let w = Eio.Buf_write.create 1024 in
  Ws.write_frame ~mask:mask w { Ws.fin; rsv1; opcode; payload };
  Eio.Flow.copy_string (Eio.Buf_write.serialize_to_string w) browser

let%fixture ears browser = Eio.Buf_read.of_flow browser ~max_size:max_int

(* the server's next frame: its first byte, and its payload *)
let%fixture hear_ r =
  let first = Eio.Buf_read.uint8 r in
  let size = match Eio.Buf_read.uint8 r with 126 -> Eio.Buf_read.BE.uint16 r | 127 -> Int64.to_int (Eio.Buf_read.BE.uint64 r) | n -> n in
  (first, Eio.Buf_read.take size r)

let%fixture text_ payload = (0x81, payload)
let%fixture ping = (0x89, "")
let%fixture closed_ code = (0x88, (Ws.close_frame code).payload)

let%test_unit "a message goes to the app and its answer back; a websocket that is closed or breaks off is over at once, and the app hears of it once" =
  let ended = ref 0 in
  serving (fun ch -> ch.on_text <- (fun text -> ch.send ("echo " ^ text)); ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears browser in
      say browser "one";
      Hunt_unit.check "the answer" (hear_ r = text_ "echo one");
      say browser ~opcode:Close "\003\232";
      Hunt_unit.check "the close is answered" (hear_ r = closed_ 1000);
      Eio.Promise.await over;
      let browser, over = connect () in
      Eio.Resource.close browser;
      Eio.Promise.await over);
  Hunt_unit.check "ends that the app has heard of" (!ended = 2)

let%test_unit "who tells many of something does not wait for one that never reads: the others hear all of it, and that one is closed once it is too far behind [budget 1000ms: 40 MB through sockets]" =
  let channels = ref [] and gone = ref 0 in
  serving (fun ch -> channels := ch :: !channels; ch.on_close <- (fun () -> incr gone)) (fun ~clock:_ connect ->
      let _deaf, over = connect () in
      Eio.Fiber.yield ();
      let others = List.init 2 (fun _ -> ears (fst (connect ()))) in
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
  serving ~ping_every:0.01 (fun ch -> ch.on_close <- (fun () -> incr ended)) (fun ~clock:_ connect ->
      let there, there_over = connect () and _vanished, over = connect () in
      let r = ears there in
      let rec answer n = if n > 0 then begin Hunt_unit.check "asked" (hear_ r = ping); say there ~opcode:Pong ""; answer (n - 1) end in
      Eio.Fiber.first (fun () -> Eio.Promise.await over) (fun () -> answer max_int);
      Hunt_unit.check "only the silent one is gone" (!ended = 1 && not (Eio.Promise.is_resolved there_over));
      Eio.Promise.await there_over)

let%test_unit "whoever may not stay is closed, and one of whom that cannot be said, too [budget 1000ms: waits for a few looks]" =
  let ended = ref 0 and failures = ref 0 and looks = ref 0 in
  let may_stay = ref (fun () -> incr looks; true) in
  let setup (ch : Ws_channel.t) = ch.may_stay <- (fun () -> !may_stay ()); ch.on_close <- (fun () -> incr ended) in
  serving ~ping_every:0.01 ~failed:(fun _ -> incr failures) setup (fun ~clock:_ connect ->
      let ends_with code =
        let browser, over = connect () in
        let r = ears browser in
        let rec frame () = match hear_ r with first, _ when first = fst ping -> say browser ~opcode:Pong ""; frame () | other -> other in
        Hunt_unit.check_eq "how it is closed" ~expected:(closed_ code) ~got:(frame ());
        Eio.Promise.await over
      in
      may_stay := (fun () -> incr looks; !looks < 3);
      ends_with 1008;
      may_stay := (fun () -> failwith "the database is away");
      ends_with 1011);
  Hunt_unit.check "asked again and again, and closed once" (!looks = 3 && !ended = 2 && !failures = 1)

let%test_unit "who calls for a look gets it at once, once for many calls, and from another domain; the answer counts as ever" =
  let looks = ref 0 and channel = ref None in
  let setup (ch : Ws_channel.t) = channel := Some ch; ch.may_stay <- (fun () -> incr looks; !looks < 3) in
  serving ~ping_every:60. setup (fun ~clock connect ->
      let browser, over = connect () in
      let r = ears browser in
      let rec until n = if !looks < n then begin Eio.Time.sleep clock 0.001; until n end in
      while !channel = None do Eio.Time.sleep clock 0.001 done;
      let look () = (Option.get !channel).look () in
      for _ = 1 to 5 do look () done;
      until 1;
      Eio.Time.sleep clock 0.005;
      Hunt_unit.check "five calls, one look" (!looks = 1);
      Domain.join (Domain.spawn look);
      until 2;
      look ();
      Hunt_unit.check_eq "the third says no" ~expected:(closed_ 1008) ~got:(hear_ r);
      Eio.Promise.await over;
      look ())

let%test_unit "what a client has asked for is as long as it has to be, and takes the time it takes [budget 1000ms: 40 MB through a socket, waits]" =
  let clock_ = ref None in
  let answer (ch : Ws_channel.t) = function
    | "much" -> for _ = 1 to 5 do ch.send (String.make (8 * 1024 * 1024) 'x') done
    | _ -> Eio.Time.sleep (Option.get !clock_) 0.1; ch.send "late"
  in
  serving ~ping_every:0.01 (fun ch -> ch.on_text <- answer ch) (fun ~clock connect ->
      clock_ := Some clock;
      let browser, over = connect () in
      let r = ears browser in
      let rec text () = match hear_ r with first, payload when first = 0x81 -> payload | _ -> text () in
      say browser "much";
      for _ = 1 to 5 do Eio.Time.sleep clock 0.015; Hunt_unit.check "a piece" (String.length (text ()) = 8 * 1024 * 1024) done;
      say browser "slow";
      Hunt_unit.check "an answer that takes longer than silence may last" (text () = "late");
      Hunt_unit.check "still there" (not (Eio.Promise.is_resolved over)))

let%test_unit "a client that pings and does not read is not read either, until it does [budget 1000ms: waits until nothing goes on]" =
  serving ignore (fun ~clock connect ->
      let browser, _ = connect () in
      (* 40 MB: Linux has room for some of them on the way, and for as many answers *)
      let pings = 300_000 and sent = ref 0 and payload = String.make 125 'p' in
      let thousand =
        let w = Eio.Buf_write.create 200_000 in
        for _ = 1 to 1000 do Ws.write_frame ~mask:mask w (frame ~payload Ping) done;
        Eio.Buf_write.serialize_to_string w
      in
      let rec still before = Eio.Time.sleep clock 0.05; if !sent > before then still !sent in
      Eio.Fiber.both
        (fun () -> while !sent < pings do Eio.Flow.copy_string thousand browser; sent := !sent + 1000 done)
        (fun () ->
          still (-1);
          Hunt_unit.check (Printf.sprintf "it has to stop, and %d were taken" !sent) (!sent < pings);
          let r = ears browser in
          for _ = 1 to pings do Hunt_unit.check "each is answered" (hear_ r = (0x8a, payload)) done))

let%test_unit "flush waits until the client has taken all, or is gone" =
  let steps = ref [] in
  let step s = steps := s :: !steps in
  serving (fun ch -> ch.on_text <- (fun _ -> ch.send (String.make 4_000_000 'x'); step "sent"; ch.flush (); step "taken")) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears browser in
      say browser "one";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it waits" (!steps = [ "sent" ]);
      ignore (hear_ r);
      say browser "two";
      for _ = 1 to 20 do Eio.Fiber.yield () done;
      Hunt_unit.check "it has gone on" (!steps = [ "sent"; "taken"; "sent" ]))

let%test_unit "what the app's callback raises is told, and closes the websocket with 1011" =
  let told = ref [] in
  serving ~failed:(fun e -> told := e :: !told) (fun ch -> ch.on_text <- (fun _ -> failwith "no such room")) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say browser "one";
      Hunt_unit.check "closed" (hear_ (ears browser) = closed_ 1011);
      Eio.Promise.await over);
  Hunt_unit.check "told" (!told = [ Failure "no such room" ])

let%test_unit "a text that is no UTF-8 closes the connection (1007) and never reaches the app; binary data does" =
  let got = ref [] in
  serving (fun ch -> ch.on_text <- (fun text -> got := text :: !got); ch.on_binary <- (fun bytes -> got := bytes :: !got)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      say browser "Gr\xc3\xbc\xc3\x9fe";
      say browser ~opcode:Binary "\xff\x00";
      say browser "a letter cut in half: \xc3";
      say browser "after";
      Hunt_unit.check "closed" (hear_ (ears browser) = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "what the app got" (!got = [ "\xff\x00"; "Grüße" ])

let%test_unit "compressed: a corrupt message closes the connection (1007) and never reaches the app" =
  let got = ref [] in
  serving ~compressed:`Together (fun ch -> ch.on_text <- (fun text -> got := text :: !got; ch.send text)) (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears browser in
      say browser ~rsv1:true (Deflate.compress "hello");
      Hunt_unit.check "what is small comes as it is" (hear_ r = text_ "hello");
      say browser ~rsv1:true "\xff\xff\xff";
      say browser ~rsv1:true (Deflate.compress "after");
      Hunt_unit.check "closed" (hear_ r = closed_ 1007);
      Eio.Promise.await over);
  Hunt_unit.check "only the good one" (!got = [ "hello" ])

let%test_unit "compressed: for a client that keeps nothing each message is one by itself" =
  let long = String.concat " " (List.init 400 string_of_int) in
  serving ~compressed:`Each (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send [ long; "short"; long ])) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      let r = ears browser in
      say browser "go";
      let alone () = match hear_ r with first, payload -> first = 0xc1 && Deflate.decompress payload = long in
      Hunt_unit.check "the first" (alone ());
      Hunt_unit.check "a short one" (hear_ r = text_ "short");
      Hunt_unit.check "the last" (alone ()))

let%test_unit "compressed: an inflate bomb closes with 1009 and is never materialised for the app [budget 400ms: deflates then inflates 16 MB of zeros]" =
  let bomb = Deflate.compress (String.make (Ws.max_message_size + 1) '\000') and got = ref 0 in
  Hunt_unit.check "a small one" (String.length bomb < 128 * 1024);
  serving ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> incr got)) (fun ~clock:_ connect ->
      let browser, _ = connect () in
      say browser ~rsv1:true bomb;
      Hunt_unit.check "closed" (hear_ (ears browser) = closed_ 1009));
  Hunt_unit.check "messages" (!got = 0)

let%test_unit "the app closes it once all is said, and hears no more" =
  let got = ref [] and channel = ref None in
  let setup (ch : Ws_channel.t) =
    channel := Some ch;
    ch.on_text <- (fun text -> got := text :: !got; ch.send "one"; ch.send_binary "\255"; ch.close ~code:4001 ~reason:"enough" (); ch.close (); ch.send "never said")
  in
  serving setup (fun ~clock:_ connect ->
      let browser, over = connect () in
      let r = ears browser in
      say browser "go";
      let first = hear_ r in
      let second = hear_ r in
      Hunt_unit.check "what was said before" (first = text_ "one" && second = (0x82, "\255"));
      Hunt_unit.check "the end" (hear_ r = (0x88, (Ws.close_frame ~reason:"enough" 4001).payload));
      say browser "too late";
      Hunt_unit.check "it waits for the answer" (not (Eio.Promise.is_resolved over));
      say browser ~opcode:Close (Ws.close_frame 4001).payload;
      Eio.Promise.await over;
      Hunt_unit.check "nothing after it" (Eio.Buf_read.at_end_of_input r));
  Hunt_unit.check "heard" (!got = [ "go" ] && (Option.get !channel).closed = Some (4001, "enough"))

let%test_unit "why it was closed" =
  let why = ref None in
  let setup (ch : Ws_channel.t) = ch.on_close <- (fun () -> why := ch.closed) in
  serving setup (fun ~clock:_ connect ->
      let ends what end_ ~answer ~expected =
        let browser, over = connect () in
        end_ browser;
        (match answer with Some answer -> Hunt_unit.check (what ^ ": the answer") (hear_ (ears browser) = answer) | None -> Eio.Resource.close browser);
        Eio.Promise.await over;
        Hunt_unit.check what (!why = Some expected)
      in
      ends "as it says" (fun b -> say b ~opcode:Close (Ws.close_frame ~reason:"goodbye" 4000).payload) ~answer:(Some (closed_ 4000)) ~expected:(4000, "goodbye");
      ends "nothing said" (fun b -> say b ~opcode:Close "") ~answer:(Some (0x88, "")) ~expected:(1005, "");
      ends "gone" ignore ~answer:None ~expected:(1006, "");
      ends "a code that nobody says" (fun b -> say b ~opcode:Close (Ws.close_frame 1006).payload) ~answer:(Some (closed_ 1002)) ~expected:(1002, "");
      ends "bytes, and the app reads none" (fun b -> say b ~opcode:Binary "\255"; say b ~opcode:Close (Ws.close_frame 1000).payload)
        ~answer:(Some (0x88, (Ws.close_frame ~reason:"only texts are read here" 1003).payload)) ~expected:(1003, "only texts are read here"))

let%test_unit "a message in parts is one, and what is none ends the websocket" =
  let got = ref [] in
  serving ~max_message:10 (fun ch -> ch.on_text <- (fun text -> got := text :: !got)) (fun ~clock:_ connect ->
      let ends what code says =
        let browser, over = connect () in
        List.iter (fun (fin, rsv1, opcode, payload) -> say browser ~fin ~rsv1 ~opcode payload) says;
        Hunt_unit.check what (hear_ (ears browser) = closed_ code);
        Eio.Promise.await over
      in
      ends "in parts, with a pong between" 1000 [ (false, false, Text, "ha"); (true, false, Pong, ""); (false, false, Continuation, "r"); (true, false, Continuation, "e"); (true, false, Close, "\003\232") ];
      ends "another before the end" 1002 [ (false, false, Text, "a"); (true, false, Text, "b") ];
      ends "the end of nothing" 1002 [ (true, false, Continuation, "b") ];
      ends "compressed, without having agreed on it" 1002 [ (true, true, Text, "b") ];
      ends "too large" 1009 [ (true, false, Text, "12345678901") ];
      ends "too large, in parts" 1009 [ (false, false, Text, "123456"); (false, false, Continuation, "78901") ]);
  Hunt_unit.check "got" (!got = [ "hare" ])
