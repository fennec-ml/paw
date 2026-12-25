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

(* unless one side says otherwise it goes on, and before HTTP/1.1 only if the client says so (RFC 9112 §9.3) *)
let goes_on head =
  (not (Headers.has_token head.headers "connection" "close")) && (head.version = "HTTP/1.1" || Headers.has_token head.headers "connection" "keep-alive")

let to_request ~scheme ~remote_ip head =
  let named, path, query_string = Http.split_target head.target in
  let host = Host_pattern.normalize (match named with Some host -> host | None -> Option.value (Headers.get head.headers "host") ~default:"") in
  Http.make_request ~meth:(Http.meth_of_string head.meth) ~path ~query_string ~headers:head.headers ~host ~scheme ~remote_ip ~version:head.version ()
