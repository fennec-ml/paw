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
    | { kind = `Regular_file; _ } as stat -> Ok (file, stat)
    | _ -> Error None)

(* So much of it as was there when the client was told its size: a log may grow meanwhile, and that must not run into the next answer. *)
let send file flow ~first ~length ~sent =
  let buffer = Cstruct.create (min length at_once) in
  let rec go left =
    if left = 0 then Whole
    else
      match Eio.File.pread file ~file_offset:(Optint.Int63.of_int (first + length - left)) [ Cstruct.sub buffer 0 (min left (Cstruct.length buffer)) ] with
      | exception End_of_file -> Cut (Some "the file became shorter while it was sent")
      | exception (Eio.Io _ as e) -> Cut (Some (Access.failure e (Printexc.get_raw_backtrace ())))
      | n ->
        Eio.Flow.write flow [ Cstruct.sub buffer 0 n ];
        sent := !sent + n;
        go (left - n)
  in
  go length

(* It is the same file as long as it has the same size and was written at the same moment, which the disk knows to the nanosecond. *)
let etag_of (stat : Eio.File.Stat.t) = Printf.sprintf "\"%Lx-%x\"" (Int64.bits_of_float stat.mtime) (Optint.Int63.to_int stat.size)

let send_file flow ~(req : Http.request) ~(resp : Http.response) ~head ~sent file (stat : Eio.File.Stat.t) =
  let length = Optint.Int63.to_int stat.size in
  let has_body = req.meth <> Http.HEAD in
  let whole headers = head resp.status (("content-length", string_of_int length) :: headers); if has_body then send file flow ~first:0 ~length ~sent else Whole in
  if resp.status <> 200 || (req.meth <> Http.GET && has_body) then (resp.status, whole [])
  else begin
    let etag = match Headers.get resp.headers "etag" with Some etag -> etag | None -> etag_of stat in
    let own = [ ("etag", etag); ("last-modified", Http_date.format stat.mtime); ("accept-ranges", "bytes") ] in
    match Http_semantics.portion ~etag:(Some etag) ~mtime:(Some stat.mtime) ~length req.headers with
    | `Whole -> (200, whole own)
    | `Not_modified -> head 304 own; (304, Whole)
    | `Unsatisfiable -> head 416 (("content-range", Printf.sprintf "bytes */%d" length) :: ("content-length", "0") :: own); (416, Whole)
    | `Part { first; last } ->
      let part = last - first + 1 in
      head 206 (("content-range", Printf.sprintf "bytes %d-%d/%d" first last length) :: ("content-length", string_of_int part) :: own);
      (206, if has_body then send file flow ~first ~length:part ~sent else Whole)
  end

let send_chunks w ~(req : Http.request) ~(resp : Http.response) ~head ~sent ~content_type ~keep_alive produce =
  let has_body = req.meth <> Http.HEAD in
  (* HTTP/1.0 has no chunks: there a body ends with its connection *)
  let in_chunks = req.version <> "HTTP/1.0" in
  (* events are small, and there may be thousands who wait for them *)
  let is_events = String.starts_with ~prefix:"text/event-stream" content_type in
  let gzip =
    if (not is_events) && Responder.encoding ~req ~status:resp.status ~content_type resp.headers = Gzip then Some (if has_body then Some (Gzip.stream ()) else None)
    else None
  in
  let own = if in_chunks then [ ("transfer-encoding", "chunked") ] else [] in
  let own = if gzip <> None then ("content-encoding", "gzip") :: own else own in
  let own = if Mime.compressible content_type && (not is_events) && not (Headers.mem resp.headers "vary") then ("vary", "Accept-Encoding") :: own else own in
  head ~keep_alive:(keep_alive && in_chunks) own;
  let put_piece s =
    if s <> "" then begin
      if in_chunks then begin put w (Printf.sprintf "%x\r\n" (String.length s)); put w s; put w "\r\n" end else put w s;
      Eio.Buf_write.flush w;
      sent := !sent + String.length s
    end
  in
  let emit s = if s <> "" then put_piece (match gzip with Some (Some gzip) -> Gzip.piece gzip s | _ -> s) in
  match if has_body then produce emit with
  | () ->
    (match gzip with Some (Some gzip) -> put_piece (Gzip.ending gzip) | _ -> ());
    if in_chunks && has_body then begin put w "0\r\n\r\n"; Eio.Buf_write.flush w end;
    if in_chunks then Whole else Cut None
  | exception e ->
    let why = Access.failure e (Printexc.get_raw_backtrace ()) in
    Eio.Fiber.check (); (* the client is gone *)
    (* without the last chunk, so that the client does not take it for all *)
    Cut (Some why)

let stream w flow ~fs ~(req : Http.request) ~(resp : Http.response) ~keep_alive ~sent (stream : Conn.stream) =
  let head ?(keep_alive = keep_alive) ~content_type status more =
    let its_own = List.fold_left (fun headers (name, _) -> if Headers.mem headers name then Headers.delete headers name else headers) resp.headers (("content-length", "") :: more) in
    let headers = if Http.has_body status then Headers.put its_own "content-type" content_type else its_own in
    head w ~status ~headers:(more @ headers) ~keep_alive;
    Eio.Buf_write.flush w
  in
  match stream with
  | _ when not (Http.has_body resp.status) -> whole w resp ~keep_alive; Eio.Buf_write.flush w; (resp.status, Whole)
  | File (path, _) when leads_out path ->
    (404, Refused (Printf.sprintf "send_file does not send %S: a path with \"..\" or a NUL in it could lead out of its folder" path))
  | File (path, content_type) -> (
    Eio.Switch.run @@ fun sw ->
    match opened ~sw ~fs path with
    | Error why -> (404, Nothing why)
    | Ok (file, stat) -> send_file flow ~req ~resp ~head:(head ~content_type) ~sent file stat)
  | Chunked (content_type, produce) ->
    (resp.status, send_chunks w ~req ~resp ~head:(fun ~keep_alive own -> head ~keep_alive ~content_type resp.status own) ~sent ~content_type ~keep_alive produce)
