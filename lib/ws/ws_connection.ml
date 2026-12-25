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
  let ws = Ws_channel.make ?protocol ~send_binary:(send Binary) ~flush:(fun () -> until_waiting_at_most 0) ~close (send Text) in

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
  let rec watch ~silent ~before =
    match Eio.Time.with_timeout clock ping_every (fun () -> Ok (Eio.Promise.await interrupted)) with
    | Ok `Too_slow -> `Close 1013 (* Try Again Later *)
    | Ok `Said -> Eio.Time.sleep clock farewell; `Gone (* it should have answered by now *)
    | Error `Timeout ->
      let now = came () and is_busy = Eio.Buf_write.pending_bytes w > 0 in
      let silent = if now <> before || is_busy || Atomic.get allowed = max_int then 0 else silent + 1 in
      if silent = patience then `Gone
      else
        match ws.may_stay () with
        | true -> if not is_busy then post (frame Ping); watch ~silent ~before:now
        | false -> `Close 1008 (* Policy Violation *)
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception e -> failed e (Printexc.get_raw_backtrace ()); `Close 1011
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
    let last = Eio.Fiber.any ((fun () -> read None) :: (fun () -> watch ~silent:0 ~before:(came ())) :: Option.to_list (Option.map going_away leaving)) in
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
