(* One connection of HTTP/2 (RFC 9113): many requests at once, each on a stream of its own.

   One fiber reads the frames, and each request is answered in a fiber of its own. All are on one domain and nobody waits in the middle
   of a frame, so frames never get into each other. What is written is sent by one more fiber, and what several streams have written in
   the same moment leaves together. *)

open Http2_connection

let rec send_what_is_written t () =
  if not t.is_written then Bell.await t.written;
  t.is_written <- false;
  match Eio.Buf_write.flush t.w with () -> send_what_is_written t () | exception Eio.Buf_write.Flush_aborted -> `Stop_daemon

let goaway t code why =
  let last = Bytes.create 8 in
  Bytes.set_int32_be last 0 (Int32.of_int t.last);
  Bytes.set_int32_be last 4 (Int32.of_int code);
  Frame.put t.w ~kind:Frame.goaway ~stream:0 (Bytes.to_string last ^ why);
  sent t

(* A fiber of its own looks at the time: with TLS a read that is given up ends the connection, and there may be streams on it to which
   nothing has to come. Returns when nothing was asked for so long that the connection ends. *)
let rec watch t =
  if t.dispatch.patience.seconds = infinity then Eio.Fiber.await_cancel ();
  Eio.Time.sleep t.dispatch.clock (t.dispatch.patience.seconds /. 4.);
  if t.open_ > 0 || now t -. t.quiet_since < t.dispatch.patience.seconds then begin Http2_incoming.look_for_who_is_late t; watch t end

let reader t =
  let next () =
    match Frame.read t.r with
    | frame ->
      (* whoever only asks and does not read is not read either *)
      if Eio.Buf_write.pending_bytes t.w > 4 * burst then Eio.Buf_write.flush t.w;
      frame
    | exception Frame.Too_long -> raise (Ends (Frame.frame_size_error, "a frame that is too long"))
  in
  let first = next () in
  if first.kind <> Frame.settings || Frame.(has first ack) then wrong "it has to begin with its settings";
  Http2_incoming.settings t first;
  while true do Http2_incoming.take t next (next ()) done

let serve (dispatch : Dispatch.t) ~sw ~peer ~scheme ~remote_ip flow r w =
  let now = dispatch.patience.now () in
  let t =
    { dispatch; sw; scheme; remote_ip; r; w; streams = Hashtbl.create 16; theirs = Hpack.table (); ours = Hpack.table (); block = Buffer.create 256;
      written = Bell.make (); is_written = false; can_send = usual_window; may_come = window; owed = 0; their_window = usual_window;
      room = Hpack.usual; least_room = Hpack.usual; last = 0; open_ = 0; held = 0; quiet_since = now; nonsense = 0; nonsense_since = now; is_leaving = false; is_fresh = true; is_closed = false; finished = Bell.make () }
  in
  (* before any reading is given up: with TLS nothing could be sent behind that *)
  let farewell code why = goaway t code why; Eio.Buf_write.flush w; `Farewell in
  let read () =
    match
      if Patience.wait dispatch.patience (fun () -> Eio.Buf_read.take (String.length Frame.preface) r) <> Frame.preface then wrong "it does not begin as HTTP/2 does";
      reader t
    with
    | () | (exception (End_of_file | Eio.Time.Timeout)) -> `Gone
    | exception Ends (code, why) -> Dispatch.log_nobody dispatch ~remote_ip ~status:400 ~bytes:0 why; farewell code why
  in
  let watch () = watch t; farewell Frame.no_error "" in
  let stopped () =
    Eio.Promise.await (Drain.stopped dispatch.drain);
    (* its first request may be on its way *)
    if t.is_fresh then Eio.Time.sleep dispatch.clock Drain.first_request_grace;
    t.is_leaving <- true;
    goaway t Frame.no_error "";
    while t.open_ > 0 do Bell.await t.finished done;
    Eio.Buf_write.flush w;
    `Farewell
  in
  (* whoever still answers does it for nobody *)
  let close () =
    settle t;
    t.is_closed <- true;
    Hashtbl.fold (fun _ s all -> s :: all) t.streams [] |> List.iter (fun s -> s.is_over <- true; s.stop ())
  in
  Drain.arrive dispatch.drain;
  Eio.Fiber.fork_daemon ~sw (send_what_is_written t);
  Frame.put_settings w [ (3, most_streams); (4, stream_window); (6, most_headers) ];
  Frame.put_number w ~kind:Frame.window_update ~stream:0 (window - usual_window);
  sent t;
  match Fun.protect ~finally:close (fun () -> Eio.Fiber.any [ read; watch; stopped ]) with
  | `Gone -> ()
  | `Farewell -> Peer.linger peer flow ~clock:dispatch.clock ~patience:dispatch.patience
