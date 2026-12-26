(* A request and an answer, and how what is in them is written. *)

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

let%test "meth GET"           = meth_of_string "GET" = GET
let%test "meth POST"          = meth_of_string "POST" = POST
let%test "meth PATCH"         = meth_of_string "PATCH" = PATCH
let%test "meth unknown"       = meth_of_string "BREW" = Other "BREW"
let%test "meth empty"         = meth_of_string "" = Other ""
let%test "meth case-sensitive" = meth_of_string "get" = Other "get"

let string_of_meth = function
  | GET -> "GET" | POST -> "POST" | PUT -> "PUT" | DELETE -> "DELETE"
  | PATCH -> "PATCH" | HEAD -> "HEAD" | OPTIONS -> "OPTIONS" | Other s -> s

let%test "meth round-trips"   = string_of_meth (meth_of_string "DELETE") = "DELETE"

(* a status that is not here has none, which is allowed *)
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

let%test "reason 200" = reason_phrase 200 = "OK"
let%test "reason 201" = reason_phrase 201 = "Created"
let%test "reason 404" = reason_phrase 404 = "Not Found"
let%test "reason 422" = reason_phrase 422 = "Unprocessable Entity"
let%test "reason 429" = reason_phrase 429 = "Too Many Requests"
let%test "reason unknown" = reason_phrase 999 = ""

let has_body status = status >= 200 && status <> 204 && status <> 304

type request = {
  meth : meth;
  path : string;              (* its one form, see {!Path.plain}, without the query *)
  raw_path : string;          (* as the client wrote it *)
  query_string : string;      (* the raw query, parsed lazily by the conn on demand *)
  headers : (string * string) list;
  body : string;
  host : string;              (* normalized Host without a port (""=absent) *)
  scheme : string;            (* "http" | "https" *)
  remote_ip : string option;  (* the peer's IP, when the transport knows it *)
  version : string;           (* "HTTP/1.1" etc. *)
}

let make_request ?(query_string = "") ?(headers = []) ?(body = "") ?(host = "") ?(scheme = "http") ?(remote_ip = None) ?(version = "HTTP/1.1") ~meth ~path () =
  { meth; path = Path.plain path; raw_path = path; query_string; headers; body; host; scheme; remote_ip; version }

let%test "a request has the one form of its path, and what the client wrote beside it" =
  let r = make_request ~meth:GET ~path:"//admin/./users/%35/" () in
  r.path = "/admin/users/5" && r.raw_path = "//admin/./users/%35/" && (make_request ~meth:GET ~path:"" ()).path = "/"

type response = { status : int; headers : (string * string) list; body : string }

let respond ?(status = 200) ?(headers = []) ?(content_type = "text/plain; charset=utf-8") body =
  (* one that stands among the headers is meant, and two would leave it to the browser which to believe *)
  let headers = if headers <> [] && Headers.mem headers "content-type" then headers else ("content-type", content_type) :: headers in
  { status; headers; body }
let%test "what an answer is, it says once" =
  (respond ~headers:[ ("Content-Type", "text/javascript") ] "x").headers = [ ("Content-Type", "text/javascript") ]
  && (respond ~headers:[ ("x", "y") ] "x").headers = [ ("content-type", "text/plain; charset=utf-8"); ("x", "y") ]

let text ?status ?headers s = respond ?status ?headers ~content_type:"text/plain; charset=utf-8" s
let%test "text default 200"   = (text "hi").status = 200

let html ?status ?headers s = respond ?status ?headers ~content_type:"text/html; charset=utf-8" s
let%test "html ct"            = List.assoc "content-type" (html "x").headers = "text/html; charset=utf-8"

let json ?status ?headers s = respond ?status ?headers ~content_type:"application/json" s
let%test "json status"        = (json ~status:201 ~headers:[("x","y")] "{}").status = 201
let%test "json ct"            = List.assoc "content-type" (json ~status:201 ~headers:[("x","y")] "{}").headers = "application/json"
let%test "json extra header"  = List.mem ("x","y") (json ~status:201 ~headers:[("x","y")] "{}").headers

(* as in a query or a form, where a plus means a space *)
let percent_decode s = Path.decode ~plus:' ' s
let%test "decode %20"         = percent_decode "a%20b" = "a b"
let%test "decode +"           = percent_decode "a+b" = "a b"
let%test "decode utf-8"       = percent_decode "%C3%A9" = "\xc3\xa9"
let%test "decode no-op"       = percent_decode "plain" = "plain"
let%test "decode lone %"      = percent_decode "100%" = "100%"
let%test "decode bad hex"     = percent_decode "%ZZ" = "%ZZ"

let utf_8 = Path.utf_8
let%test "a text stays as it is" = utf_8 "Grüße 🦊" = "Grüße 🦊"
let%test "U+FFFD stands for bytes that are no letter" = utf_8 "a\xffb\xc3" = "a\u{FFFD}b\u{FFFD}"

let percent_encode = Path.encode

let encode_query pairs = String.concat "&" (List.map (fun (name, value) -> percent_encode name ^ "=" ^ percent_encode value) pairs)

let parse_query query =
  let pair text =
    match String.index_opt text '=' with
    | Some i -> (percent_decode (String.sub text 0 i), percent_decode (String.sub text (i + 1) (String.length text - i - 1)))
    | None -> (percent_decode text, "")
  in
  if query = "" then [] else List.filter_map (fun text -> if text = "" then None else Some (pair text)) (String.split_on_char '&' query)

let%test "query empty"        = parse_query "" = []
let%test "query single"       = parse_query "a=1" = [("a", "1")]
let%test "query multi"        = parse_query "a=1&b=2" = [("a", "1"); ("b", "2")]
let%test "query flag"         = parse_query "debug" = [("debug", "")]
let%test "query decode +"     = parse_query "q=hello+world" = [("q", "hello world")]
let%test "query decode %"     = parse_query "q=%C3%A9" = [("q", "\xc3\xa9")]
let%test "query empty val"    = parse_query "k=" = [("k", "")]
let%test "query trailing &"   = parse_query "a=1&" = [("a", "1")]
let%test "query leading &"    = parse_query "&a=1" = [("a", "1")]
let%test "query skip &&"      = parse_query "a=1&&b=2" = [("a", "1"); ("b", "2")]
let%test "query value with =" = parse_query "a=1=2" = [("a", "1=2")]
let%test "query only &"       = parse_query "&&&" = []
let%test "query %20 in value" = parse_query "q=John%20Doe" = [("q", "John Doe")]
let%test "query decoded key"  = parse_query "a%2Bb=1" = [("a+b", "1")]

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

let%test "split no query"     = split_target "/path" = (None, "/path", "")
let%test "split with query"   = split_target "/p?a=1" = (None, "/p", "a=1")
let%test "split empty query"  = split_target "/p?" = (None, "/p", "")
let%test "split root"         = split_target "/" = (None, "/", "")
let%test "split empty"        = split_target "" = (None, "", "")
let%test "split double ?"     = split_target "/p?a?b" = (None, "/p", "a?b")
let%test "split query only"   = split_target "?x=1" = (None, "", "x=1")

let%test "split an address"   =
  split_target "http://example.com:8080//p?a=http://b/" = (Some "example.com:8080", "//p", "a=http://b/")
  && split_target "HTTPS://me:pw@example.com?a=1" = (Some "example.com", "", "a=1") && split_target "http://example.com" = (Some "example.com", "", "")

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
let%test "a text in a page is a text" = escape_html {|<a href='x'>"R&D"</a>|} = "&lt;a href=&#39;x&#39;&gt;&quot;R&amp;D&quot;&lt;/a&gt;"
let%test "what has nothing to escape is not copied" = let text = "Grüße" in escape_html text == text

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

let%test "whatever a text has in it, it is JSON" = escape_json "a\"b\\c\nd\te\001f\127\xffg" = {|a\"b\\c\nd\te\u0001f\u007f|} ^ "\u{fffd}g"
