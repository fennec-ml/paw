(* One connection of HTTP/1: its requests are answered one after the other. *)

(* Answers to requests that came in one go leave together, up to this. Beyond it the client has to take some of them first: it could
   ask for thousands in the time that it takes nothing. *)
let burst = 256 * 1024

(* what one connection has for all its requests *)
type t = {
  dispatch : Dispatch.t;
  patience : Patience.t;
  peer : Peer.t;
  flow : Peer.socket;
  scheme : string;
  remote_ip : string option;
  r : Eio.Buf_read.t;
  w : Out.t;
  out : int array; (* where the parser says what it has found *)
  http2 : unit -> unit; (* goes on when the client begins with that *)
  is_empty : unit -> bool; (* nothing that has come waits in between, as in TLS *)
  mutable is_first : bool;
  mutable is_unsettled : bool; (* it still counts as one from which nothing has come *)
}

(* While something of the request is still on its way, closing would make the system throw away what was sent, and the client would not
   get its answer. So that is taken for a moment. *)
let close_slowly t = Out.flush t.w; Peer.linger t.peer t.flow ~clock:t.dispatch.clock ~patience:t.patience

let settle t = if t.is_unsettled then begin t.is_unsettled <- false; Drain.depart t.dispatch.drain end

(* somebody wants to see how many of these there are, too *)
let refuse t status why =
  let resp = Request_error.as_text (Refused (status, Http.make_request ~meth:GET ~path:"/" ())) in
  Response_writer.whole t.w resp ~keep_alive:false;
  Dispatch.log_nobody t.dispatch ~remote_ip:t.remote_ip ~status ~bytes:(String.length resp.body) why;
  if status = 408 (* nothing comes *) then Out.flush t.w else close_slowly t

(* As long as the next request is there already, answers are collected: many that came in one go are answered with a few writes. *)
let sent t ~keep_alive = if not (keep_alive && Eio.Buf_read.buffered_bytes t.r > 0) || Out.pending t.w > burst then Out.flush t.w

let respond t conn resp ~keep_alive =
  Answer.respond t.dispatch conn resp ~whole:(Response_writer.whole t.w ~keep_alive);
  sent t ~keep_alive;
  keep_alive

let send t conn ~keep_alive =
  let whole = Response_writer.whole t.w ~keep_alive and stream = Response_writer.stream t.w t.flow ~fs:t.dispatch.fs ~keep_alive in
  let keep_alive = Answer.send t.dispatch conn ~whole ~stream && keep_alive in
  sent t ~keep_alive;
  keep_alive

(* what the connection is from here on, or the answer that it does not become that *)
let websocket t conn { Conn.setup; origins; protocols; max_message } =
  match Ws_handshake.answer ?origins ~protocols ~host:(Conn.host conn) (Conn.req conn) with
  | Error resp -> Error resp
  | Ok { compressed; protocol; headers } -> (
    match Dispatch.hooked t.dispatch conn { status = 101; headers = headers @ Conn.resp_headers conn; body = "" } with
    | Error resp -> Error resp
    | Ok resp ->
      Response_writer.switch_protocols t.w resp;
      Ok
        (fun () ->
          Drain.websocket t.dispatch.drain (fun () ->
              Eio.Switch.run @@ fun sw ->
              Eio.Buf_write.with_flow t.flow @@ fun w ->
              Ws_connection.serve ~sw ~clock:t.dispatch.clock ~came:(fun () -> Peer.came t.peer) ~compressed ?protocol ~max_message
                ~leaving:(Drain.over t.dispatch.drain) ~failed:(Dispatch.websocket_failed t.dispatch conn) t.r w setup);
          close_slowly t))

let incoming t (req : Http.request) framing ~at_most =
  let go_ahead () = Out.string t.w "HTTP/1.1 100 Continue\r\n\r\n"; Out.flush t.w in
  let go_ahead = if req.version <> "HTTP/1.0" && Headers.has_token req.headers "expect" "100-continue" then Some go_ahead else None in
  Incoming.make ~flow:(t.flow :> Body.source) ~patience:t.patience ~at_most ~go_ahead t.r framing

(* What the handlers have made of a request, and what is left of its body: that has to be gone before the next one. *)
let conn_of t (req : Http.request) = function
  | Incoming.Nothing -> (Dispatch.conn t.dispatch req, None)
  | framing -> (
    let (`Whole at_most | `Stream at_most) as policy = Dispatch.policy t.dispatch req in
    let body = incoming t req framing ~at_most in
    match
      Dispatch.check_form req.headers;
      match policy with
      | `Whole _ -> Dispatch.conn t.dispatch { req with body = Incoming.whole body }
      | `Stream _ -> Dispatch.conn t.dispatch ~body:(Incoming.source body) req
    with
    | conn -> (conn, Some body)
    | exception Body.Refused (status, why) -> (Dispatch.refuse t.dispatch req status why, Some body))

(* [`Next] when another request can follow *)
let answer t head framing =
  let req = Request_head.to_request ~scheme:t.scheme ~remote_ip:t.remote_ip head in
  let conn, body = conn_of t req framing in
  (* a stream may still be reading while it is sent *)
  let left_over () = match body with Some body when not (Incoming.ended body) -> Some body | _ -> None in
  let can_go_on = match left_over () with Some body -> Incoming.is_nearly_over body | None -> true in
  (* once the server is told to stop, an answer closes its connection *)
  let keep_alive = can_go_on && Request_head.goes_on head && not (Drain.stopping t.dispatch.drain) in
  let after keep_alive =
    match left_over () with
    | None -> if keep_alive then `Next else `End
    | Some body when keep_alive -> (
      Out.flush t.w;
      match Incoming.pass_over body with () -> `Next | exception Body.Refused _ -> `End)
    | Some _ -> close_slowly t; `End
  in
  match Conn.websocket conn with
  | Some _ when left_over () <> None -> after (respond t conn (Http.text ~status:400 "A websocket does not begin with a body") ~keep_alive)
  | Some wanted -> ( match websocket t conn wanted with Ok session -> `Websocket session | Error resp -> after (respond t conn resp ~keep_alive))
  | None -> after (send t conn ~keep_alive)

let read t = match Request_head.read ~patience:t.patience t.r t.out with outcome -> outcome | exception e -> settle t; raise e

let rec requests t =
  match Peer.direct t.peer with
  (* nothing of the next request is there, so until then this needs neither a fiber nor a buffer *)
  | Some socket when Eio.Buf_read.buffered_bytes t.r = 0 && t.is_empty () && Poller.is_quiet socket ->
    Out.rest t.w;
    Poller.Rest { socket; seconds = t.patience.seconds; next = (fun ~ready -> if ready then requests t else begin settle t; Over end) }
  | _ -> request t

and request t =
  match read t with
  | End -> settle t; Over
  | Http2 ->
    settle t;
    if t.is_first then t.http2 () else refuse t 400 "HTTP/2 in the middle of HTTP/1";
    Over
  | Refused (status, why) -> settle t; refuse t status why; Over
  | Head head -> (
    t.is_first <- false;
    match Incoming.framing ~version:head.version head.headers with
    | exception Body.Refused (status, why) -> settle t; refuse t status why; Over
    | framing -> (
      Drain.enter t.dispatch.drain;
      settle t;
      match answer t head framing with
      | `Next -> Drain.leave t.dispatch.drain; requests t
      | `End -> Drain.leave t.dispatch.drain; Over
      (* it is no request that is being answered: when the server stops, it is closed *)
      | `Websocket session -> Drain.leave t.dispatch.drain; session (); Over
      | exception e -> Drain.leave t.dispatch.drain; raise e))

let serve dispatch ~patience ~peer ~write ~is_empty ~scheme ~remote_ip ~http2 flow r =
  let t =
    { dispatch; patience; peer; flow; scheme; remote_ip; r; w = Out.make write; out = Http_parse.make_out (); http2; is_empty; is_first = true;
      is_unsettled = true }
  in
  Drain.arrive dispatch.drain;
  requests t
