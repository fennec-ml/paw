(* From a request to its answer, whatever protocol both are sent with. *)

type endpoint = { handler : Pipeline.t; allowed : path:string -> Http.meth list; body : Http.meth -> string -> Body.policy option;
  on_error : (Conn.t -> Request_error.t -> Http.response) option }

let compile endpoint =
  { handler = Endpoint.handler endpoint; on_error = Endpoint.errors endpoint; allowed = (fun ~path -> Endpoint.allowed_methods endpoint ~path); body = Endpoint.body endpoint }

type t = {
  endpoints : host:string -> endpoint list;
  max_body : int;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  patience : Patience.t;
  request_timeout : float;
  on_error : Request_error.t -> Http.response;
  on_access : (Access.t -> unit) option;
  secret_paths : Secret_paths.t;
  drain : Drain.t;
}

(* The endpoint knows best what its errors look like. A page for an error that fails itself may not leave anybody without an answer. *)
let answer_to t conn what =
  match Conn.on_error conn with
  | None -> t.on_error what
  | Some answer -> (
    match answer conn what with
    | resp -> resp
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check ();
      Setting.tell "the answer to an error of %s has failed: %s" (Secret_paths.hide t.secret_paths (Conn.path conn)) (Access.failure exn backtrace);
      t.on_error what)

(* The access log tells a failure. Without one it is told here, so that none is silent. *)
let failed t conn (req : Http.request) error what =
  let resp = answer_to t conn what in
  (* some exceptions the app answers as a refusal, a 404 or 403: these are no failures *)
  let error = if resp.status >= 500 then Some error else None in
  if Conn.access_sink conn = None && t.on_access = None then Option.iter (Setting.tell "%s %s: %s" (Http.string_of_meth req.meth) (Secret_paths.hide t.secret_paths req.path)) error;
  Conn.fail conn ?error resp

let refused t conn (req : Http.request) status why = Conn.fail conn ~error:why (answer_to t conn (Refused (status, req)))

(* A deadline is a timer and a scope of its own for each request, which costs more than all else here. It would catch only a handler
   that waits for something, so there is none unless somebody wants it. When it comes, all that the handler has begun is cancelled. What
   is sent while it is made comes later, so an event stream is not cut. *)
let run t handler conn =
  let req = Conn.req conn in
  let attempt () =
    match handler conn with
    | conn -> Ok conn
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      Eio.Fiber.check (); (* it is no failure of the handler that the connection is over *)
      Error (`Raised (exn, backtrace))
  in
  match if t.request_timeout <= 0. then attempt () else Eio.Time.with_timeout t.clock t.request_timeout attempt with
  | Ok conn -> conn
  | Error `Timeout -> failed t conn req "handler timeout" (Handler_timeout req)
  | Error (`Raised (Body.Refused (status, why), _)) -> refused t conn req status why
  | Error (`Raised (exn, backtrace)) -> failed t conn req (Access.failure exn backtrace) (Handler_exception (exn, req))

let%fixture status_of c = match Conn.resp c with Some r -> r.Http.status | None -> 0
let%fixture run_at_root ?(timeout = 1.0) ?(on_error = Request_error.as_text) env handler =
  let t =
    { endpoints = (fun ~host:_ -> []); max_body = 0; clock = Eio.Stdenv.clock env; fs = Eio.Stdenv.fs env; patience = Patience.none; request_timeout = timeout;
      on_error; on_access = None; secret_paths = Secret_paths.none; drain = Drain.create () }
  in
  run t handler (Conn.make (Http.make_request ~meth:GET ~path:"/" ()))

let%test "normal handler → 200" =
  Eio_main.run @@ fun env ->
  status_of (run_at_root env (fun c -> Conn.text c "ok")) = 200

let%test "hung handler → 503 [budget 250ms: waits out its 50 ms deadline]" =
  Eio_main.run @@ fun env ->
  status_of (run_at_root ~timeout:0.05 env (fun _ -> Eio.Fiber.await_cancel ())) = 503

let%test "throwing handler → 500" =
  Eio_main.run @@ fun env ->
  status_of (run_at_root env (fun _ -> failwith "boom")) = 500

let%test_unit "a failed request keeps what the paws around its handler set up, and nothing that it had prepared itself" =
  Eio_main.run @@ fun env ->
  let logger c = Conn.before_send (Conn.request_access_log c ignore) (fun r -> { r with Http.headers = ("x-paw", "1") :: r.Http.headers }) in
  let handler c = ignore (Conn.set_header (logger c) "x-own" "1"); failwith "boom" in
  let c = run_at_root env handler in
  let sent = Headers.get (Conn.apply_before_send c (Option.get (Conn.resp c))).Http.headers in
  Hunt_unit.check "it is logged, with its reason" (Conn.access_sink c <> None && Conn.error c = Some {|Failure("boom")|});
  Hunt_unit.check "a paw's header is there, the handler's is not" (sent "x-paw" = Some "1" && sent "x-own" = None);
  Hunt_unit.check "nobody caches it" (sent "cache-control" = Some "no-store");
  let refuse = function Request_error.Handler_exception _ -> Http.text ~status:404 "Not here" | e -> Request_error.as_text e in
  let c = run_at_root ~on_error:refuse env handler in
  Hunt_unit.check "a refusal is an answer, not a failure" (status_of c = 404 && Conn.error c = None)

let%test_unit "sub-fibers cancelled at deadline [budget 250ms: waits out its deadline]" =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t0 = Eio.Time.now clock in
  let c = run_at_root ~timeout:0.05 env
    (fun c -> Eio.Fiber.both (fun () -> Eio.Time.sleep clock 10.0) (fun () -> Eio.Time.sleep clock 10.0); c) in
  Hunt_unit.check "returns at deadline, not after 10s" (Eio.Time.now clock -. t0 < 1.0);
  Hunt_unit.check "503" (status_of c = 503)

(* Of the endpoints of this host each gets a connection of its own, and the first that answers has it. One that does not has left no
   trace. *)
let conn t ?body (req : Http.request) =
  let endpoints = t.endpoints ~host:req.host in
  (* the first with answers of its own to an error is asked for one when nobody is there for this *)
  let rec first own = function
    | [] ->
      let conn = match own with Some conn -> conn | None -> Conn.make req in
      let allowed = List.sort_uniq compare (List.concat_map (fun endpoint -> endpoint.allowed ~path:req.path) endpoints) in
      Conn.respond conn (Request_error.no_answer ~on_error:(answer_to t conn) req allowed)
    | (endpoint : endpoint) :: others ->
      let conn = run t endpoint.handler (Conn.make ?body ?on_error:endpoint.on_error req) in
      if Conn.answered conn then conn else first (if own = None && endpoint.on_error <> None then Some conn else own) others
  in
  first None endpoints

let policy t (req : Http.request) =
  match List.find_map (fun endpoint -> endpoint.body req.meth req.path) (t.endpoints ~host:req.host) with Some policy -> policy | None -> `Whole t.max_body

(* The app would see an empty form, and whoever has sent it would look for the mistake there. *)
let check_form headers =
  match Headers.get headers "content-type" with
  | Some v when Multipart.is_form v && Multipart.boundary_of_content_type v = None ->
    raise (Body.Refused (400, "multipart/form-data without a boundary of 1 to 70 characters"))
  | _ -> ()

let refuse t (req : Http.request) status why =
  let on_error = List.find_map (fun (endpoint : endpoint) -> endpoint.on_error) (t.endpoints ~host:req.host) in
  refused t (Conn.make ?on_error req) req status why

let answered conn = match Conn.resp conn with Some resp -> resp | None -> Http.text ~status:404 "Not Found"

(* When what a paw does last fails, such as keeping the session, the answer would claim something that is not so. The failure is the
   answer then. The other hooks may still say something of that, unless one of them fails again. *)
let hooked t conn resp =
  match Conn.apply_before_send conn resp with
  | resp -> Ok resp
  | exception exn -> (
    let backtrace = Printexc.get_raw_backtrace () in
    Eio.Fiber.check ();
    let req = Conn.req conn in
    let resp = answered (failed t conn req (Access.failure exn backtrace) (Handler_exception (exn, req))) in
    Error (match Conn.apply_before_send conn resp with resp -> resp | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception _ -> resp))

let finished t conn resp = Responder.finalize ~now:(Eio.Time.now t.clock) ~req:(Conn.req conn) resp

let tell t ?sink event =
  let quietly f = try f event with (Eio.Cancel.Cancelled _ as e) -> raise e | _ -> () in
  Option.iter quietly t.on_access;
  Option.iter quietly sink

(* Without anybody who listens the event is not even made. *)
let log t ?meth ?error conn ~status ~bytes =
  match (t.on_access, Conn.access_sink conn) with
  | None, None -> ()
  | _, sink ->
    let req = Conn.req conn in
    let meth = match meth with Some meth -> meth | None -> Http.string_of_meth req.meth in
    let error = match error with Some _ -> error | None -> Conn.error conn in
    tell t ?sink
      (Access.make ~meth ~path:(Secret_paths.hide t.secret_paths req.path) ~status ~dur_us:(Conn.elapsed_us conn) ~bytes ~ip:(Conn.remote_ip conn) ~req_id:(Request_id.current conn) ~error
         ~version:req.version ~host:req.host ~referer:(Option.map (Secret_paths.hide_url t.secret_paths) (Headers.get req.headers "referer")) ~user_agent:(Headers.get req.headers "user-agent") ())

let log_nobody t ~remote_ip ~status ~bytes why =
  if t.on_access <> None then tell t (Access.make ~meth:"" ~path:"" ~status ~dur_us:0 ~bytes ~ip:remote_ip ~error:(Some why) ())

let websocket_failed t conn exn backtrace =
  let error = Access.failure exn backtrace in
  if t.on_access = None && Conn.access_sink conn = None then Setting.tell "WS %s: %s" (Secret_paths.hide t.secret_paths (Conn.path conn)) error
  else log t conn ~meth:"WS" ~error ~status:500 ~bytes:0
