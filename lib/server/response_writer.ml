(* Puts an answer on the wire as HTTP/1 has it. *)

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

let stream w flow ~fs ~(req : Http.request) ~resp ~keep_alive ~sent stream =
  (* HTTP/1.0 has no chunks: there a body ends with its connection *)
  let in_chunks = req.version <> "HTTP/1.0" and unended = ref false in
  let head ~status ~headers ~in_pieces =
    unended := in_pieces && not in_chunks;
    let headers = if in_pieces && in_chunks then ("transfer-encoding", "chunked") :: Headers.delete headers "transfer-encoding" else headers in
    head w ~status ~headers ~keep_alive:(keep_alive && not !unended);
    Eio.Buf_write.flush w
  in
  let piece s =
    if in_chunks then begin put w (Printf.sprintf "%x\r\n" (String.length s)); put w s; put w "\r\n" end else put w s;
    Eio.Buf_write.flush w
  in
  let last () = if in_chunks then begin put w "0\r\n\r\n"; Eio.Buf_write.flush w end in
  match Answer_stream.send { head; bytes = (fun bytes -> Eio.Flow.write flow [ bytes ]); piece; last } ~fs ~req ~resp ~sent stream with
  | status, Answer_stream.Whole when !unended -> (status, Answer_stream.Cut None)
  | ended -> ended
