(* The frames that a client sends, and the requests that come of them. *)

open Http2_connection

(* a request *)

let answer t s handle =
  s.is_answered <- true;
  Drain.enter t.dispatch.drain;
  settle t;
  let ended () = Drain.leave t.dispatch.drain; Hashtbl.remove t.streams s.id; release t s in
  let handled cancel =
    s.stop <- (fun () -> Eio.Cancel.cancel cancel Given_up);
    let conn = handle () in
    if Conn.websocket conn <> None then reset t s Frame.http_1_1_required
    else if not (Answer.send t.dispatch conn ~whole:(whole t s) ~stream:(stream t s)) then reset t s Frame.internal_error
    else begin
      if not s.has_ended then send t s 0 ~ends:true (fun _ _ -> ());
      (* nobody wants what is still on its way *)
      if not (is_whole s) then reset t s Frame.no_error
    end
  in
  Eio.Fiber.fork ~sw:t.sw (fun () ->
      Fun.protect ~finally:ended (fun () ->
          match Eio.Cancel.sub handled with
          | () -> ()
          | exception _ when s.is_over -> ()
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception _ -> reset t s Frame.internal_error))

let give_back_to t (s : stream) n =
  s.owed <- s.owed + n;
  if s.owed >= stream_window / 4 && not (s.is_over || is_whole s || t.is_closed) then begin
    Frame.put_number t.w ~kind:Frame.window_update ~stream:s.id s.owed;
    s.may_come <- s.may_come + s.owed;
    s.owed <- 0;
    sent t
  end

let go_ahead t s body = if body.go_ahead then begin body.go_ahead <- false; head t s ~status:100 ~headers:[] ~ends:false end

let source t s body =
  let rec read into =
    Option.iter raise body.failed;
    if not (Cstruct.is_empty body.next) then begin
      let n = min (Cstruct.length body.next) (Cstruct.length into) in
      Cstruct.blit body.next 0 into 0 n;
      body.next <- Cstruct.shift body.next n;
      give_back t n;
      give_back_to t s n;
      n
    end
    else
      match Queue.take_opt body.pieces with
      | Some piece -> body.next <- Cstruct.of_string piece; read into
      | None when body.ended -> raise End_of_file
      | None -> go_ahead t s body; Bell.await body.came; read into
  in
  Body.from read

let refuse t s status why = answer t s (fun () -> Dispatch.refuse t.dispatch s.req status why)

let begins ?handle t id req ~ends =
  let length = Http2_request.length req in
  if ends && Option.value length ~default:0 > 0 then raise Http2_request.Malformed;
  let (`Whole at_most | `Stream at_most) as policy = if ends then `Whole 0 else Dispatch.policy t.dispatch req in
  let body =
    if ends then None
    else
      Some
        { at_most; is_streamed = (match policy with `Stream _ -> true | `Whole _ -> false); length; text = Buffer.create (match (policy, length) with `Whole _, Some n -> min n 65536 | _ -> 0); pieces = Queue.create (); next = Cstruct.empty; came = Bell.make ();
          go_ahead = Headers.has_token req.headers "expect" "100-continue"; got = 0; ended = false; failed = None; since = now t; then_ = 0 }
  in
  let s =
    { id; req; can_send = t.their_window; may_come = stream_window; owed = 0; room = Bell.make (); body; has_ended = false; is_over = false; is_answered = false; stop = ignore }
  in
  Hashtbl.replace t.streams id s;
  t.open_ <- t.open_ + 1;
  match body with
  | None -> answer t s (Option.value handle ~default:(fun () -> Dispatch.conn t.dispatch req))
  | Some body -> (
    match
      Dispatch.check_form req.headers;
      if Option.value length ~default:0 > at_most then raise (Body.Refused (413, Printf.sprintf "a body has at most %d bytes here" at_most))
    with
    | exception Body.Refused (status, why) -> refuse t s status why
    | () -> (
      match policy with
      | `Stream _ -> answer t s (fun () -> Dispatch.conn t.dispatch ~body:(source t s body) req)
      | `Whole _ -> go_ahead t s body (* it is answered when all of it is there *)))

(* what comes *)

let fail t s body status why =
  if s.is_answered then begin
    if body.failed = None then body.failed <- Some (Body.Refused (status, why));
    Bell.ring body.came
  end
  else refuse t s status why

let body_ended t s body =
  if body.length <> None && body.length <> Some body.got then begin
    body.failed <- Some (Body.Refused (400, "a body of another length than it says"));
    Bell.ring body.came;
    reset t s Frame.protocol_error
  end
  else begin
    body.ended <- true;
    if s.is_answered then Bell.ring body.came
    else answer t s (fun () -> Dispatch.conn t.dispatch { s.req with body = Buffer.contents body.text })
  end

let data t (frame : Frame.t) =
  if frame.stream = 0 then wrong "data of no stream";
  let size = String.length frame.payload in
  t.may_come <- t.may_come - size;
  if t.may_come < 0 then raise (Ends (Frame.flow_control_error, "more than was allowed"));
  if size = 0 && not Frame.(has frame end_stream) then nonsense t;
  match Hashtbl.find_opt t.streams frame.stream with
  | None -> if frame.stream > t.last then wrong "data of a stream that nobody has begun"; give_back t size
  | Some { body = None | Some { ended = true; _ }; _ } -> raise (Ends (Frame.stream_closed, "data behind the end of a stream"))
  | Some ({ body = Some body; _ } as s) -> (
    s.may_come <- s.may_come - size;
    let text = match Frame.content frame with Some text -> text | None -> wrong "more to fill it up than there is" in
    let length = String.length text in
    if s.may_come < 0 then begin give_back t size; reset t s Frame.flow_control_error end
    else begin
      body.got <- body.got + length;
      if body.got - body.then_ >= pace then begin body.then_ <- body.got; body.since <- now t end;
      let keeps = body.failed = None && not (s.is_answered && not body.is_streamed) in
      if body.got > body.at_most then begin
        give_back t size;
        if keeps then fail t s body 413 (Printf.sprintf "a body has at most %d bytes here" body.at_most)
      end
      else if not keeps then give_back t size
      else if body.is_streamed then begin
        if length > 0 then Queue.add text body.pieces;
        give_back t (size - length);
        give_back_to t s (size - length);
        Bell.ring body.came
      end
      else begin
        give_back t size;
        give_back_to t s size;
        if t.held + length > most_held && t.held > Buffer.length body.text then reset t s Frame.refused_stream
        else begin Buffer.add_string body.text text; t.held <- t.held + length end
      end;
      if Frame.(has frame end_stream) && not s.is_over then if keeps && body.got <= body.at_most then body_ended t s body else body.ended <- true
    end)

(* The rest of a block comes at once, and nothing else in between. *)
let rec block t next (frame : Frame.t) text parts =
  if Frame.(has frame end_headers) then text
  else begin
    let more : Frame.t = next () in
    if more.kind <> Frame.continuation || more.stream <> frame.stream then wrong "headers without their end";
    if parts = 32 || String.length text + String.length more.payload > most_headers then raise (Ends (Frame.enhance_your_calm, "headers without an end"));
    block t next more (text ^ more.payload) (parts + 1)
  end

let tell_reset t id code = Frame.put_number t.w ~kind:Frame.rst_stream ~stream:id code; sent t; nonsense t

(* nobody can say what it was, and somebody wants to see how many of these there are *)
let too_many_headers t id ~ends =
  if not ends then tell_reset t id Frame.enhance_your_calm
  else begin
    let req = Http.make_request ~meth:GET ~path:"/" ~version:"HTTP/2.0" () in
    begins t id req ~ends:true ~handle:(fun () -> Dispatch.refuse t.dispatch req 431 "request head too large")
  end

let headers t next (frame : Frame.t) =
  let id = frame.stream in
  if id land 1 = 0 then wrong "a stream that is none of the client";
  let first = match Frame.content ~skip:(if Frame.(has frame with_priority) then 5 else 0) frame with Some text -> text | None -> wrong "headers that are none" in
  let block = block t next frame first 0 in
  let headers = try Hpack.read t.theirs ~at_most:most_headers block with Hpack.Wrong -> raise (Ends (Frame.compression_error, "headers that nobody can read")) in
  let ends = Frame.(has frame end_stream) in
  match Hashtbl.find_opt t.streams id with
  | Some ({ body = Some ({ ended = false; _ } as body); _ } as s) ->
    (* what stands behind a body, which nobody here asks for *)
    if ends then body_ended t s body else begin reset t s Frame.protocol_error end
  | Some _ -> raise (Ends (Frame.stream_closed, "headers behind the end of a stream"))
  | None when id <= t.last -> tell_reset t id Frame.stream_closed
  | None -> (
    t.last <- id;
    if t.is_leaving || t.open_ >= most_streams then tell_reset t id Frame.refused_stream
    else
      match Option.map (Http2_request.to_request ~scheme:t.scheme ~remote_ip:t.remote_ip) headers with
      | None -> too_many_headers t id ~ends
      | Some req -> ( try begins t id req ~ends with Http2_request.Malformed -> tell_reset t id Frame.protocol_error)
      | exception Http2_request.Malformed -> tell_reset t id Frame.protocol_error)

let rst_stream t (frame : Frame.t) =
  if String.length frame.payload <> 4 then raise (Ends (Frame.frame_size_error, "a reset of another size"));
  if frame.stream = 0 || frame.stream > t.last then wrong "a reset of a stream that nobody has begun";
  nonsense t;
  Option.iter (fun s -> forget t s; s.stop ()) (Hashtbl.find_opt t.streams frame.stream)

let window_update t (frame : Frame.t) =
  if String.length frame.payload <> 4 then raise (Ends (Frame.frame_size_error, "a window of another size"));
  let more = Frame.number frame.payload 0 land 0x7fffffff in
  if frame.stream = 0 then begin
    if more = 0 then wrong "a window that does not grow";
    if t.can_send + more > largest_window then raise (Ends (Frame.flow_control_error, "a window that is too large"));
    t.can_send <- t.can_send + more;
    if t.can_send <= more then Hashtbl.iter (fun _ (s : stream) -> Bell.ring s.room) t.streams
  end
  else
    match Hashtbl.find_opt t.streams frame.stream with
    | None -> if frame.stream > t.last then wrong "a window of a stream that nobody has begun"
    | Some s when more = 0 -> reset t s Frame.protocol_error
    | Some s when s.can_send + more > largest_window -> reset t s Frame.flow_control_error
    | Some s -> s.can_send <- s.can_send + more; Bell.ring s.room

let settings t (frame : Frame.t) =
  if frame.stream <> 0 then wrong "settings of a stream";
  let size = String.length frame.payload in
  if Frame.(has frame ack) then begin if size <> 0 then raise (Ends (Frame.frame_size_error, "settings of another size")) end
  else begin
    if size mod 6 <> 0 then raise (Ends (Frame.frame_size_error, "settings of another size"));
    nonsense t;
    let set = function
      | 1, room ->
        (* a smaller one in between has emptied the table *)
        t.room <- room;
        t.least_room <- min room t.least_room
      | 2, push -> if push > 1 then wrong "a setting that is none"
      | 4, window ->
        if window > largest_window then raise (Ends (Frame.flow_control_error, "a window that is too large"));
        let more = window - t.their_window in
        t.their_window <- window;
        Hashtbl.iter
          (fun _ (s : stream) ->
            s.can_send <- s.can_send + more;
            if s.can_send > largest_window then raise (Ends (Frame.flow_control_error, "a window that is too large"));
            Bell.ring s.room)
          t.streams
      | 5, size -> if size < 16384 || size > 0xffffff then wrong "a setting that is none"
      | _ -> ()
    in
    List.iter set (Frame.settings_in frame.payload);
    Frame.put t.w ~kind:Frame.settings ~flags:Frame.ack ~stream:0 "";
    sent t
  end

let ping t (frame : Frame.t) =
  if frame.stream <> 0 then wrong "a ping of a stream";
  if String.length frame.payload <> 8 then raise (Ends (Frame.frame_size_error, "a ping of another size"));
  if not Frame.(has frame ack) then begin
    nonsense t;
    Frame.put t.w ~kind:Frame.ping ~flags:Frame.ack ~stream:0 frame.payload;
    sent t
  end

let take t next (frame : Frame.t) =
  let kind = frame.kind in
  if kind = Frame.data then data t frame
  else if kind = Frame.headers then headers t next frame
  else if kind = Frame.window_update then window_update t frame
  else if kind = Frame.rst_stream then rst_stream t frame
  else if kind = Frame.settings then settings t frame
  else if kind = Frame.ping then ping t frame
  else if kind = Frame.push_promise then wrong "a client promises nothing"
  else if kind = Frame.continuation then wrong "more headers of nothing"
  else if kind = Frame.goaway then begin if frame.stream <> 0 then wrong "a farewell of a stream" end
  else nonsense t (* priorities, and what nobody knows *)

(* Whose body comes too slowly is told so. *)
let look_for_who_is_late t =
  let now = now t and seconds = t.dispatch.patience.seconds in
  let late s =
    match s.body with
    | Some ({ ended = false; failed = None; _ } as body) when now -. body.since >= seconds ->
      (* it is not the client's fault if nobody here has read what came *)
      if Queue.is_empty body.pieces && Cstruct.is_empty body.next then Some (s, body) else begin body.since <- now; None end
    | _ -> None
  in
  let all = Hashtbl.fold (fun _ s all -> match late s with Some one -> one :: all | None -> all) t.streams [] in
  List.iter (fun (s, body) -> if body.is_streamed || not s.is_answered then fail t s body 408 "the body does not go on") all
