(* Puts an answer on the wire: one that is in memory, a file, or what is made while it is sent. *)

(* the bytes go directly to the buffer — no per-line Printf.sprintf allocation *)
let put = Eio.Buf_write.string

(* defang CR/LF in a header value so no paw can split the response by reflecting client
   input into a header (header injection / response splitting). The common case has no
   control byte, so we only allocate when one is present. *)
let harmless v =
  let ends c = c = '\r' || c = '\n' || c = '\000' in
  if String.exists ends v then String.map (fun c -> if ends c then ' ' else c) v
  else v

(* a name as well, which has no colon and no space either *)
let harmless_name k =
  let ends = function '\000' .. ' ' | ':' | '\x7f' -> true | _ -> false in
  if String.exists ends k then String.map (fun c -> if ends c then '-' else c) k else k

let put_header w k v = put w (harmless_name k); put w ": "; put w (harmless v); put w "\r\n"

let head w ~status ~headers ~keep_alive =
  put w "HTTP/1.1 "; put w (string_of_int status); put w " "; put w (Http.reason_phrase status); put w "\r\n";
  List.iter (fun (k, v) -> put_header w k v) headers;
  put w "connection: "; put w (if keep_alive then "keep-alive" else "close"); put w "\r\n\r\n"

let switch_protocols w (resp : Http.response) =
  put w "HTTP/1.1 101 Switching Protocols\r\n";
  List.iter (fun (k, v) -> put_header w k v) resp.headers;
  put w "\r\n";
  Eio.Buf_write.flush w

let whole (w : Eio.Buf_write.t) (resp : Http.response) ~keep_alive =
  let has_body = Http.has_body resp.status in
  (* Responder has said how long it is; what does not come from there, as a 400, has not *)
  let headers =
    if (not has_body) || Headers.mem resp.headers "content-length" then resp.headers
    else resp.headers @ [ ("content-length", string_of_int (String.length resp.body)) ]
  in
  head w ~status:resp.status ~headers ~keep_alive;
  if has_body then put w resp.body

(* ──── what is not in memory ──── *)

type ended = Whole | Cut of string option | Nothing of (exn * Printexc.raw_backtrace) option | Refused of string

let at_once = 64 * 1024

(* A name that a visitor has written can be in it: it must not lead out of its folder, and to the system a path ends at a NUL. *)
let leads_out path = String.contains path '\000' || List.mem ".." (String.split_on_char '/' path)

(* What is there but cannot be opened is a failure, of the rights or for want of files. All else is no file. *)
let opened ~sw ~fs path =
  match Eio.Path.open_in ~sw Eio.Path.(fs / path) with
  | exception (Eio.Io _ as e) -> let backtrace = Printexc.get_raw_backtrace () in Error (if Sys.file_exists path then Some (e, backtrace) else None)
  | file -> (
    match Eio.File.stat file with
    | { kind = `Regular_file; size; _ } -> Ok (file, Optint.Int63.to_int size)
    | _ -> Error None)

(* So much of it as was there when the client was told its size: a log may grow meanwhile, and that must not run into the next answer. *)
let send file flow ~size ~sent =
  let buffer = Cstruct.create (min size at_once) in
  let rec go left =
    if left = 0 then Whole
    else
      match Eio.Flow.single_read file (Cstruct.sub buffer 0 (min left (Cstruct.length buffer))) with
      | exception End_of_file -> Cut (Some "the file became shorter while it was sent")
      | exception (Eio.Io _ as e) -> Cut (Some (Access.failure e (Printexc.get_raw_backtrace ())))
      | n ->
        Eio.Flow.write flow [ Cstruct.sub buffer 0 n ];
        sent := !sent + n;
        go (left - n)
  in
  go size

let stream w flow ~fs ~(req : Http.request) ~(resp : Http.response) ~keep_alive ~sent (stream : Conn.stream) =
  let has_body = req.meth <> Http.HEAD in
  let head ?(keep_alive = keep_alive) content_type more =
    head w ~status:resp.status ~headers:(more @ Headers.put (Headers.delete resp.headers "content-length") "content-type" content_type) ~keep_alive;
    Eio.Buf_write.flush w
  in
  match stream with
  | _ when not (Http.has_body resp.status) -> whole w resp ~keep_alive; Eio.Buf_write.flush w; Whole
  | File (path, _) when leads_out path ->
    Refused (Printf.sprintf "send_file does not send %S: a path with \"..\" or a NUL in it could lead out of its folder" path)
  | File (path, content_type) -> (
    Eio.Switch.run @@ fun sw ->
    match opened ~sw ~fs path with
    | Error why -> Nothing why
    | Ok (file, size) ->
      head content_type [ ("content-length", string_of_int size) ];
      if has_body then send file flow ~size ~sent else Whole)
  | Chunked (content_type, produce) -> (
    (* HTTP/1.0 has no chunks: there a body ends with its connection *)
    let in_chunks = req.version <> "HTTP/1.0" in
    head content_type ~keep_alive:(keep_alive && in_chunks) (if in_chunks then [ ("transfer-encoding", "chunked") ] else []);
    let emit s =
      if s <> "" then begin
        if in_chunks then begin put w (Printf.sprintf "%x\r\n" (String.length s)); put w s; put w "\r\n" end else put w s;
        Eio.Buf_write.flush w;
        sent := !sent + String.length s
      end
    in
    match if has_body then produce emit with
    | () ->
      if in_chunks && has_body then begin put w "0\r\n\r\n"; Eio.Buf_write.flush w end;
      if in_chunks then Whole else Cut None
    | exception e ->
      let why = Access.failure e (Printexc.get_raw_backtrace ()) in
      Eio.Fiber.check (); (* the client is gone *)
      (* without the last chunk, so that the client does not take it for all *)
      Cut (Some why))
