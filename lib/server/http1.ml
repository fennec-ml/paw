(* One connection of HTTP/1: its requests are answered one after the other. *)

(* Answers to requests that came in one go leave together, up to this. Beyond it the client has to take some of them first: it could
   ask for thousands in the time that it takes nothing. *)
let burst = 256 * 1024

(* what one connection has for all its requests *)
type t = {
  dispatch : Dispatch.t;
  sw : Eio.Switch.t;
  peer : Peer.t;
  flow : Peer.socket;
  scheme : string;
  remote_ip : string option;
  r : Eio.Buf_read.t;
  w : Eio.Buf_write.t;
  out : int array; (* where the parser says what it has found *)
  mutable is_fresh : bool; (* its first request is not read yet *)
}

(* While something of the request is still on its way, closing would make the system throw away what was sent, and the client would not
   get its answer. So that is taken for a moment. *)
let close_slowly t = Eio.Buf_write.flush t.w; Peer.linger t.peer t.flow ~clock:t.dispatch.clock ~patience:t.dispatch.patience

let settle t = if t.is_fresh then begin t.is_fresh <- false; Drain.depart t.dispatch.drain end

(* somebody wants to see how many of these there are, too *)
let refuse t status why =
  let resp = Request_error.as_text (Refused (status, Http.make_request ~meth:GET ~path:"/" ())) in
  Response_writer.whole t.w resp ~keep_alive:false;
  Dispatch.log_nobody t.dispatch ~remote_ip:t.remote_ip ~status ~bytes:(String.length resp.body) why;
  if status = 408 (* nothing comes *) then Eio.Buf_write.flush t.w else close_slowly t

(* sends what is in memory *)
let send_as_it_is t ?error conn resp ~keep_alive =
  let resp = Dispatch.finished t.dispatch conn resp in
  Response_writer.whole t.w resp ~keep_alive;
  Dispatch.log t.dispatch conn ?error ~status:resp.status ~bytes:(String.length resp.body);
  (* As long as the next request is there already, answers are collected: many that came in one go are answered with a few writes. *)
  if not (keep_alive && Eio.Buf_read.buffered_bytes t.r > 0) || Eio.Buf_write.pending_bytes t.w > burst then Eio.Buf_write.flush t.w;
  keep_alive

let send t ?error conn resp ~keep_alive =
  match Dispatch.hooked t.dispatch conn resp with Ok resp | Error resp -> send_as_it_is t ?error conn resp ~keep_alive

(* sends what is not, while it is read or made *)
let send_stream t conn stream ~keep_alive =
  let req = Conn.req conn in
  match Dispatch.hooked t.dispatch conn (Conn.resp_skeleton conn) with
  | Error resp -> send_as_it_is t conn resp ~keep_alive
  | Ok resp -> (
    let sent = ref 0 in
    let log ?error status = Dispatch.log t.dispatch conn ?error ~status ~bytes:!sent in
    match Response_writer.stream t.w t.flow ~fs:t.dispatch.fs ~req ~resp ~keep_alive ~sent stream with
    | status, Whole -> log status; keep_alive
    | status, Cut error -> log ?error status; false
    | _, Nothing None -> send t conn (t.dispatch.on_error (No_route req)) ~keep_alive
    | _, Nothing (Some (e, backtrace)) -> send t ~error:(Access.failure e backtrace) conn (t.dispatch.on_error (Handler_exception (e, req))) ~keep_alive
    | _, Refused why -> send t ~error:why conn (t.dispatch.on_error (No_route req)) ~keep_alive
    | exception e -> log resp.status; raise e (* the client is gone, which is how most event streams end *))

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
              Ws_connection.serve ~sw:t.sw ~clock:t.dispatch.clock ~came:(fun () -> Peer.came t.peer) ~compressed ?protocol ~max_message
                ~leaving:(Drain.over t.dispatch.drain) ~failed:(Dispatch.websocket_failed t.dispatch conn) t.r t.w setup);
          close_slowly t))

(* The app would see an empty form, and whoever has sent it would look for the mistake there. *)
let check_form headers =
  match Headers.get headers "content-type" with
  | Some v when Multipart.is_form v && Multipart.boundary_of_content_type v = None ->
    raise (Body.Refused (400, "multipart/form-data without a boundary of 1 to 70 characters"))
  | _ -> ()

let incoming t (req : Http.request) framing ~at_most =
  let go_ahead () = Eio.Buf_write.string t.w "HTTP/1.1 100 Continue\r\n\r\n"; Eio.Buf_write.flush t.w in
  let go_ahead = if req.version <> "HTTP/1.0" && Headers.has_token req.headers "expect" "100-continue" then Some go_ahead else None in
  Incoming.make ~flow:(t.flow :> Body.source) ~patience:t.dispatch.patience ~at_most ~go_ahead t.r framing

(* What the handlers have made of a request, and what is left of its body: that has to be gone before the next one. *)
let conn_of t (req : Http.request) = function
  | Incoming.Nothing -> (Dispatch.conn t.dispatch req, None)
  | framing -> (
    let (`Whole at_most | `Stream at_most) as policy = Dispatch.policy t.dispatch req in
    let body = incoming t req framing ~at_most in
    match
      check_form req.headers;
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
      Eio.Buf_write.flush t.w;
      match Incoming.pass_over body with () -> `Next | exception Body.Refused _ -> `End)
    | Some _ -> close_slowly t; `End
  in
  match (Conn.websocket conn, Conn.stream conn) with
  | Some _, _ when left_over () <> None -> after (send t conn (Http.text ~status:400 "A websocket does not begin with a body") ~keep_alive)
  | Some wanted, _ -> ( match websocket t conn wanted with Ok session -> `Websocket session | Error resp -> after (send t conn resp ~keep_alive))
  | None, Some stream -> after (send_stream t conn stream ~keep_alive)
  | None, None -> after (send t conn (Dispatch.answered conn) ~keep_alive)

let rec requests t =
  match Request_head.read ~patience:t.dispatch.patience t.r t.out with
  | End -> ()
  | Refused (status, why) -> refuse t status why
  | Head head -> (
    match Incoming.framing ~version:head.version head.headers with
    | exception Body.Refused (status, why) -> refuse t status why
    | framing -> (
      Drain.enter t.dispatch.drain;
      settle t;
      match answer t head framing with
      | `Next -> Drain.leave t.dispatch.drain; requests t
      | `End -> Drain.leave t.dispatch.drain
      (* it is no request that is being answered: when the server stops, it is closed *)
      | `Websocket session -> Drain.leave t.dispatch.drain; session ()
      | exception e -> Drain.leave t.dispatch.drain; raise e))

let serve dispatch ~sw ~peer ~scheme ~remote_ip flow =
  let r = Eio.Buf_read.of_flow flow ~max_size:max_int (* whoever reads has a limit of its own *) in
  Eio.Buf_write.with_flow flow @@ fun w ->
  let t = { dispatch; sw; peer; flow; scheme; remote_ip; r; w; out = Http_parse.make_out (); is_fresh = true } in
  Drain.arrive dispatch.drain;
  Fun.protect ~finally:(fun () -> settle t) (fun () -> requests t)
