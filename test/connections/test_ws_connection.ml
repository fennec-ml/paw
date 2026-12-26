(* Ws_connection. *)
open Ws_connection

(* [connect ()] is the browser's end of a new connection, and the promise that the server is done with it *)
let serving ?ping_every ?(compressed = `No) ?(failed = ignore) ?protocol ?max_message setup test =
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

let say ?(fin = true) ?(rsv1 = false) ?(opcode = Ws.Text) browser payload =
  let w = Eio.Buf_write.create 1024 in
  Ws.write_frame ~mask:mask_ w { Ws.fin; rsv1; opcode; payload };
  Eio.Flow.copy_string (Eio.Buf_write.serialize_to_string w) browser

let ears browser = Eio.Buf_read.of_flow browser ~max_size:max_int

(* the server's next frame: its first byte, and its payload *)
let hear r =
  let first = Eio.Buf_read.uint8 r in
  let size = match Eio.Buf_read.uint8 r with 126 -> Eio.Buf_read.BE.uint16 r | 127 -> Int64.to_int (Eio.Buf_read.BE.uint64 r) | n -> n in
  (first, Eio.Buf_read.take size r)

let%test_unit "compressed: what goes out in one go is one text, for each client by itself" =
  let texts = List.init 40 (Printf.sprintf "document %d of a page, which looks like all the others of it") in
  let size = List.fold_left (fun sum text -> sum + String.length text) 0 texts in
  serving ~compressed:`Together (fun ch -> ch.on_text <- (fun _ -> List.iter ch.send texts)) (fun ~clock:_ connect ->
      let clients = List.init 2 (fun _ -> let browser, _ = connect () in (browser, ears browser, Support.inflater ())) in
      for _ = 1 to 3 do
        List.iter (fun (browser, _, _) -> say browser "a page, please") clients;
        List.iter (fun (_, r, inflate) ->
            let frames = List.map (fun _ -> hear r) texts in
            Hunt_unit.check "all are compressed" (List.for_all (fun (first, _) -> first = 0xc1) frames);
            Hunt_unit.check "and come out" (List.map (fun (_, payload) -> inflate payload) frames = texts);
            Hunt_unit.check "much smaller" (5 * List.fold_left (fun sum (_, payload) -> sum + String.length payload) 0 frames < size))
          clients
      done)
