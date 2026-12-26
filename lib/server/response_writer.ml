(* Puts an answer on the wire as HTTP/1 has it. *)

let put = Out.string

(* What a visitor has written may be in a header. With a line break in it, it could say other headers, or an answer of its own. *)
let harmless v =
  let ends c = c = '\r' || c = '\n' || c = '\000' in
  if String.exists ends v then String.map (fun c -> if ends c then ' ' else c) v
  else v

(* a name as well, which has no colon and no space either *)
let harmless_name k =
  let ends = function '\000' .. ' ' | ':' | '\x7f' -> true | _ -> false in
  if String.exists ends k then String.map (fun c -> if ends c then '-' else c) k else k

(* See header_stubs.c. All of them at once. *)
external put_headers : Bytes.t -> int -> Headers.t -> int = "paw_put_headers" [@@noalloc]
let put_headers w headers = if headers <> [] then Out.with_room w (fun buffer at -> put_headers buffer at headers)
let%test "neither a value nor a name of a header begins another one" =
  let header k v = let b = Buffer.create 100 in let w = Out.make (fun buffer ~len text -> Buffer.add_subbytes b buffer 0 len; Buffer.add_string b text) in put_headers w [ (k, v) ]; Out.flush w; Buffer.contents b in
  header "x-tag" "a\r\nset-cookie: b" = "x-tag: a  set-cookie: b\r\n"
  && header "x-a: b\r\nset-cookie" "c" = "x-a--b--set-cookie: c\r\n"

let first_line status = String.concat "" [ "HTTP/1.1 "; string_of_int status; " "; Http.reason_phrase status; "\r\n" ]
let first_lines = Array.init 600 first_line
let first_line status = if status >= 0 && status < Array.length first_lines then Array.unsafe_get first_lines status else first_line status

let head w ~status ~headers ~keep_alive =
  put w (first_line status);
  put_headers w headers;
  put w (if keep_alive then "connection: keep-alive\r\n\r\n" else "connection: close\r\n\r\n")

let switch_protocols w (resp : Http.response) =
  put w "HTTP/1.1 101 Switching Protocols\r\n";
  put_headers w resp.headers;
  put w "\r\n";
  Out.flush w

let whole w (resp : Http.response) ~keep_alive =
  let has_body = Http.has_body resp.status in
  (* Responder has said how long it is; what does not come from there, as a 400, has not *)
  let headers =
    if (not has_body) || Headers.mem resp.headers "content-length" then resp.headers
    else resp.headers @ [ ("content-length", Digits.decimal (String.length resp.body)) ]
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
    Out.flush w
  in
  let piece s =
    (* several fibers of a handler may have something at the same time *)
    Out.exclusively w @@ fun () ->
    if in_chunks then begin put w (Digits.hex (String.length s) ^ "\r\n"); put w s; put w "\r\n" end else put w s;
    Out.flush w
  in
  let last () = if in_chunks then begin put w "0\r\n\r\n"; Out.flush w end in
  match Answer_stream.send { head; bytes = (fun bytes -> Eio.Flow.write flow [ bytes ]); piece; last } ~fs ~req ~resp ~sent stream with
  | status, Answer_stream.Whole when !unended -> (status, Answer_stream.Cut None)
  | ended -> ended
