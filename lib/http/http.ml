(* Portable HTTP request/response — pure (Stdlib only), so the same types are
   shared by the native Eio server and (later) the Melange client router. No Eio,
   no cohttp here: this layer is just data + helpers. *)

type meth = GET | POST | PUT | DELETE | PATCH | HEAD | OPTIONS | Other of string

let meth_of_string = function
  | "GET" -> GET
  | "POST" -> POST
  | "PUT" -> PUT
  | "DELETE" -> DELETE
  | "PATCH" -> PATCH
  | "HEAD" -> HEAD
  | "OPTIONS" -> OPTIONS
  | s -> Other s

let string_of_meth = function
  | GET -> "GET" | POST -> "POST" | PUT -> "PUT" | DELETE -> "DELETE"
  | PATCH -> "PATCH" | HEAD -> "HEAD" | OPTIONS -> "OPTIONS" | Other s -> s

(* The standard reason phrase for a status code. An unknown code yields "" — which
   is a legal (empty) reason phrase — rather than a wrong one. *)
let reason_phrase = function
  | 100 -> "Continue" | 101 -> "Switching Protocols"
  | 200 -> "OK" | 201 -> "Created" | 202 -> "Accepted"
  | 203 -> "Non-Authoritative Information" | 204 -> "No Content" | 205 -> "Reset Content"
  | 206 -> "Partial Content"
  | 300 -> "Multiple Choices" | 301 -> "Moved Permanently" | 302 -> "Found"
  | 303 -> "See Other" | 304 -> "Not Modified" | 307 -> "Temporary Redirect"
  | 308 -> "Permanent Redirect"
  | 400 -> "Bad Request" | 401 -> "Unauthorized" | 402 -> "Payment Required"
  | 403 -> "Forbidden" | 404 -> "Not Found" | 405 -> "Method Not Allowed"
  | 406 -> "Not Acceptable" | 408 -> "Request Timeout" | 409 -> "Conflict"
  | 410 -> "Gone" | 411 -> "Length Required" | 412 -> "Precondition Failed"
  | 413 -> "Payload Too Large" | 414 -> "URI Too Long" | 415 -> "Unsupported Media Type"
  | 416 -> "Range Not Satisfiable" | 417 -> "Expectation Failed" | 418 -> "I'm a teapot"
  | 422 -> "Unprocessable Entity" | 425 -> "Too Early" | 426 -> "Upgrade Required"
  | 428 -> "Precondition Required" | 429 -> "Too Many Requests"
  | 431 -> "Request Header Fields Too Large" | 451 -> "Unavailable For Legal Reasons"
  | 500 -> "Internal Server Error" | 501 -> "Not Implemented" | 502 -> "Bad Gateway"
  | 503 -> "Service Unavailable" | 504 -> "Gateway Timeout"
  | 505 -> "HTTP Version Not Supported"
  | _ -> ""

let has_body status = status >= 200 && status <> 204 && status <> 304

type request = {
  meth : meth;
  path : string;              (* its one form, see {!Paw_path.plain}, without the query *)
  raw_path : string;          (* as the client wrote it *)
  query_string : string;      (* the raw query, parsed lazily by the conn on demand *)
  headers : (string * string) list;
  body : string;
  host : string;              (* normalized Host without a port (""=absent) *)
  scheme : string;            (* "http" | "https" *)
  remote_ip : string option;  (* the peer's IP, when the transport knows it *)
  version : string;           (* "HTTP/1.1" etc. *)
}

(* Build a request; the connection metadata defaults sensibly so tests (and a future
   client) need only the essentials. *)
let make_request ?(query_string = "") ?(headers = []) ?(body = "") ?(host = "")
    ?(scheme = "http") ?(remote_ip = None) ?(version = "HTTP/1.1") ~meth ~path () : request =
  { meth; path = Paw_path.plain path; raw_path = path; query_string; headers; body; host; scheme; remote_ip; version }

type response = { status : int; headers : (string * string) list; body : string }

let respond ?(status = 200) ?(headers = []) ?(content_type = "text/plain; charset=utf-8") body =
  { status; headers = ("content-type", content_type) :: headers; body }

let text ?status ?headers s = respond ?status ?headers ~content_type:"text/plain; charset=utf-8" s
let html ?status ?headers s = respond ?status ?headers ~content_type:"text/html; charset=utf-8" s
let json ?status ?headers s = respond ?status ?headers ~content_type:"application/json" s

(* as in a query or a form, where a plus means a space *)
let percent_decode s = Paw_path.decode ~plus:' ' s
let utf_8 = Paw_path.utf_8

let percent_encode = Paw_path.encode

(* parse "a=1&b=two+words" into percent-decoded pairs *)
let encode_query pairs = String.concat "&" (List.map (fun (name, value) -> percent_encode name ^ "=" ^ percent_encode value) pairs)

let parse_query (q : string) : (string * string) list =
  if q = "" then []
  else
    String.split_on_char '&' q
    |> List.filter_map (fun kv ->
           if kv = "" then None
           else
             match String.index_opt kv '=' with
             | Some i ->
               Some
                 ( percent_decode (String.sub kv 0 i),
                   percent_decode (String.sub kv (i + 1) (String.length kv - i - 1)) )
             | None -> Some (percent_decode kv, ""))

(* The target of a request line: a path and a query, or a whole address, with which a proxy is asked and which a server has to
   understand, too (RFC 9112, 3.2.2). The host in it counts then, and not the one of the header. *)
let split_target (target : string) : string option * string * string =
  let split from =
    let rest = if from = 0 then target else String.sub target from (String.length target - from) in
    match String.index_opt rest '?' with
    | Some i -> (String.sub rest 0 i, String.sub rest (i + 1) (String.length rest - i - 1))
    | None -> (rest, "")
  in
  let is_address scheme = String.length target > String.length scheme && String.lowercase_ascii (String.sub target 0 (String.length scheme)) = scheme in
  match if String.starts_with ~prefix:"/" target then None else List.find_opt is_address [ "http://"; "https://" ] with
  | None -> let path, query = split 0 in (None, path, query)
  | Some scheme ->
    let from = String.length scheme in
    let rec ends i = if i = String.length target || target.[i] = '/' || target.[i] = '?' then i else ends (i + 1) in
    let until = ends from in
    let host = String.sub target from (until - from) in
    (* who asks does not belong to the host *)
    let host = match String.rindex_opt host '@' with Some i -> String.sub host (i + 1) (String.length host - i - 1) | None -> host in
    let path, query = split until in
    (Some host, path, query)

(* [text] with what [code] has in place of a letter. Most texts have nothing to replace, and are given back as they are. *)
let escape code text =
  let rec first i = if i = String.length text then i else match code text.[i] with None -> first (i + 1) | Some _ -> i in
  let from = first 0 in
  if from = String.length text then text
  else begin
    let b = Buffer.create (String.length text + 16) in
    Buffer.add_substring b text 0 from;
    for i = from to String.length text - 1 do
      match code text.[i] with None -> Buffer.add_char b text.[i] | Some instead -> Buffer.add_string b instead
    done;
    Buffer.contents b
  end

let escape_html = escape (function '&' -> Some "&amp;" | '<' -> Some "&lt;" | '>' -> Some "&gt;" | '"' -> Some "&quot;" | '\'' -> Some "&#39;" | _ -> None)

let escape_json text =
  let code = function
    | '"' -> Some {|\"|}
    | '\\' -> Some {|\\|}
    | '\n' -> Some {|\n|}
    | '\r' -> Some {|\r|}
    | '\t' -> Some {|\t|}
    | c when c < ' ' || c = '\127' -> Some (Printf.sprintf {|\u%04x|} (Char.code c))
    | _ -> None
  in
  (* bytes that are no text would make it no JSON *)
  escape code (utf_8 text)
