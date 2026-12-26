(* What stands before the body of a request of HTTP/1. *)

type t = { meth : string; target : string; version : string; headers : Headers.t }
type outcome = Head of t | End | Http2 | Refused of int * string

let at_most = 64 * 1024

exception Bad of string

(* It says which app a request is for, so there is one (RFC 9112 §3.2). Before HTTP/1.1 nobody had to say it. *)
let check_host ~version headers =
  match Headers.get_all headers "host" with
  | [ _ ] -> ()
  | [] -> if version <> "HTTP/1.0" then raise (Bad "no host")
  | _ -> raise (Bad "more than one host")

(* An empty line before a request is passed over: some clients send one behind a body (RFC 9112 §2.2). *)
let pass_over_empty_line r =
  let there = Eio.Buf_read.peek r in
  if Cstruct.length there >= 2 && Cstruct.get_char there 0 = '\r' && Cstruct.get_char there 1 = '\n' then Eio.Buf_read.consume r 2

let begins_http2 r =
  let first = "PRI * HTTP/2" and there = Eio.Buf_read.peek r in
  Cstruct.length there >= String.length first && Cstruct.to_string there ~len:(String.length first) = first

let read ~(patience : Patience.t) r out =
  let parse () =
    let there = Eio.Buf_read.peek r in
    let n = Http_parse.parse there.buffer there.off there.len out Http_parse.max_headers in
    if n >= 0 then n
    else if n = Http_parse.incomplete && there.len < at_most then n
    else if n = Http_parse.malformed then raise (Bad "malformed request head")
    else raise (Body.Refused (431, "request head too large"))
  in
  let rec rest () =
    let n = parse () in
    if n >= 0 then n else begin Eio.Buf_read.ensure r (Eio.Buf_read.buffered_bytes r + 1); rest () end
  in
  let whole () =
    let n = parse () in
    if n >= 0 then n
    else
      match Patience.wait patience rest with
      | n -> n
      | exception Eio.Time.Timeout -> raise (Body.Refused (408, "the request head does not come to an end"))
      | exception (End_of_file | Eio.Buf_read.Buffer_limit_exceeded) -> raise (Bad "it ended in the middle of a request head")
  in
  let begins () =
    Eio.Buf_read.buffered_bytes r > 0
    ||
    (* the client may never want anything any more *)
    match Patience.wait patience (fun () -> Eio.Buf_read.ensure r 1) with () -> true | exception (End_of_file | Eio.Time.Timeout) -> false
  in
  if not (begins ()) then End
  else begin
    pass_over_empty_line r;
    if not (begins ()) then End
    else
      match
        let n = whole () in
        let there = Eio.Buf_read.peek r in
        let part i = Bigstringaf.substring there.buffer ~off:out.(i) ~len:out.(i + 1) in
        let rec headers i before = if i < 0 then before else let at = 7 + (4 * i) in headers (i - 1) ((part at, part (at + 2)) :: before) in
        let head = { meth = part 0; target = part 2; version = part 4; headers = headers (out.(6) - 1) [] } in
        Eio.Buf_read.consume r n;
        check_host ~version:head.version head.headers;
        head
      with
      | head -> Head head
      | exception Bad _ when begins_http2 r -> Http2
      | exception Bad why -> Refused (400, why)
      | exception Body.Refused (status, why) -> Refused (status, why)
  end

let%fixture read_ text = read ~patience:Patience.none (Eio.Buf_read.of_string text) (Http_parse.make_out ())
let%fixture get headers = "GET /den?x=1 HTTP/1.1\r\nHost: a.example:80\r\n" ^ headers ^ "\r\n"
let%test "what stands there" = read_ (get "A:  b \r\n") = Head { meth = "GET"; target = "/den?x=1"; version = "HTTP/1.1"; headers = [ ("Host", "a.example:80"); ("A", "b") ] }
let%test "an empty line before it is passed over, and not two" = (match read_ ("\r\n" ^ get "") with Head _ -> true | _ -> false) && (match read_ ("\r\n\r\n" ^ get "") with Refused (400, _) -> true | _ -> false)
let%test "nothing, or only an empty line, is the end" = read_ "" = End && read_ "\r\n" = End
let%test "one that breaks off" = match read_ "GET / HT" with Refused (400, _) -> true | _ -> false

let%test_unit "one that is too large" =
  let refused text = match read_ text with Refused (431, _) -> true | _ -> false in
  Hunt_unit.check "a long header" (refused (get ("Cookie: " ^ String.make 70_000 'x' ^ "\r\n")) || refused ("GET /" ^ String.make 70_000 'x'));
  Hunt_unit.check "without an end" (refused ("GET /" ^ String.make 70_000 'x'));
  Hunt_unit.check "many" (refused (get (String.concat "" (List.init 200 (Printf.sprintf "X-%d: 1\r\n")))))

(* unless one side says otherwise it goes on, and before HTTP/1.1 only if the client says so (RFC 9112 §9.3) *)
let goes_on head =
  (not (Headers.has_token head.headers "connection" "close")) && (head.version = "HTTP/1.1" || Headers.has_token head.headers "connection" "keep-alive")

let%fixture goes_on_ text = match read_ text with Head head -> goes_on head | _ -> false

let%test_unit "whether another one can follow" =
  let is what expected text = Hunt_unit.check what (goes_on_ text = expected) in
  is "HTTP/1.1" true (get "");
  is "it says no" false (get "Connection: Close\r\n");
  is "among others" false (get "Connection: x, close\r\n");
  is "in a second line" false (get "Connection: x\r\nConnection: close\r\n");
  is "something that only has it in it" true (get "Connection: closed-captions\r\n");
  is "HTTP/1.0" false "GET / HTTP/1.0\r\n\r\n";
  is "HTTP/1.0 that says yes" true "GET / HTTP/1.0\r\nConnection: Keep-Alive\r\n\r\n"

let to_request ~scheme ~remote_ip head =
  let named, path, query_string = Http.split_target head.target in
  let host = Host_pattern.normalize (match named with Some host -> host | None -> Option.value (Headers.get head.headers "host") ~default:"") in
  Http.make_request ~meth:(Http.meth_of_string head.meth) ~path ~query_string ~headers:head.headers ~host ~scheme ~remote_ip ~version:head.version ()

let%test "for the app" =
  match read_ (get "") with
  | Head head ->
    let req = to_request ~scheme:"https" ~remote_ip:(Some "::1") head in
    req.host = "a.example" && req.path = "/den" && req.query_string = "x=1" && req.scheme = "https" && req.meth = GET
  | _ -> false
