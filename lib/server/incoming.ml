(* The body of a request of HTTP/1, as it stands behind its head. *)

type framing = Nothing | Length of int | Chunks

let bad why = raise (Body.Refused (400, why))

(* A proxy before this server that sees the end of a body at another place takes the rest of it for the next request, or the other way
   round (request smuggling). So what could be read in two ways is refused. *)
let framing ~version headers =
  match (Headers.get_all headers "transfer-encoding", Headers.get_all headers "content-length") with
  | [], [] -> Nothing
  | [], [ v ] when v <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) v -> (
    match int_of_string_opt v with
    | Some 0 -> Nothing
    | Some n -> Length n
    | None -> raise (Body.Refused (413, "a body with more bytes than there are numbers")))
  | [], [ _ ] -> bad "invalid content-length"
  | [], _ -> bad "more than one content-length"
  | [ v ], [] when Headers.ci_equal v "chunked" && version <> "HTTP/1.0" -> Chunks
  | [ _ ], [] when version <> "HTTP/1.0" -> raise (Body.Refused (501, "unknown transfer-encoding"))
  | _, [] -> bad "unknown transfer-encoding"
  | _, _ -> bad "content-length with transfer-encoding"

(* So much of a body has to come within the timeout, whatever its size: half a kilobyte in a second, which the worst of connections
   does. Who sends a byte now and then holds nobody's place for long. *)
let pace = 16 * 1024

type t = {
  buffer : Eio.Buf_read.t;
  flow : Body.source option; (* what the buffer is filled from *)
  patience : Patience.t;
  at_most : int;
  in_chunks : bool;
  mutable left : int; (* of all, or of this chunk *)
  mutable read : int;
  mutable ended : bool;
  mutable waited : float; (* since the last [pace] of it *)
  mutable came : int; (* and so much came meanwhile *)
  mutable go_ahead : (unit -> unit) option; (* the client wants to be told that it may send *)
}

let make ?flow ~patience ~at_most ~go_ahead buffer framing =
  let left, in_chunks = match framing with Nothing -> (0, false) | Length n -> (n, false) | Chunks -> (0, true) in
  { buffer; flow; patience; at_most; in_chunks; left; read = 0; ended = framing = Nothing; waited = 0.; came = 0; go_ahead }

(* [read] says how many bytes came. What is there already never gets here, so it arms no timer. *)
let wait_for t read =
  Option.iter (fun tell -> t.go_ahead <- None; tell ()) t.go_ahead;
  let before = t.patience.now () in
  let n =
    match Patience.wait t.patience read with
    | n -> n
    | exception End_of_file -> bad "it ended in the middle of the body"
    | exception Eio.Time.Timeout -> raise (Body.Refused (408, "the body does not go on"))
  in
  t.waited <- t.waited +. t.patience.now () -. before;
  t.came <- t.came + n;
  if t.came >= pace then begin t.came <- 0; t.waited <- 0. end
  else if t.waited >= t.patience.seconds then raise (Body.Refused (408, "the body comes too slowly"));
  n

let rec need t n =
  let there = Eio.Buf_read.buffered_bytes t.buffer in
  if there < n then begin
    ignore (wait_for t (fun () -> Eio.Buf_read.ensure t.buffer (there + 1); Eio.Buf_read.buffered_bytes t.buffer - there));
    need t n
  end

(* Each chunk is "<hex-size>[;ext]\r\n<bytes>\r\n", and one of size 0 ends it, then optional trailers up to an empty line. What stands
   behind a size is passed over, but a line ends with CR LF and has no control characters: whoever sees its end elsewhere takes other
   bytes for the next request. *)
let longest_line = 8 * 1024

let line t =
  let rec ends i =
    need t (i + 1);
    match Cstruct.get_char (Eio.Buf_read.peek t.buffer) i with
    | '\r' ->
      need t (i + 2);
      if Cstruct.get_char (Eio.Buf_read.peek t.buffer) (i + 1) <> '\n' then bad "a line of a chunk that does not end where it should";
      i
    | c when (c >= ' ' || c = '\t') && c <> '\127' && i < longest_line -> ends (i + 1)
    | _ -> bad "a line of a chunk that does not end where it should"
  in
  let n = ends 0 in
  let text = Eio.Buf_read.take n t.buffer in
  Eio.Buf_read.consume t.buffer 2;
  text

let size text =
  let is_hex = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
  let n = String.length text in
  let rec digits i = if i < n && is_hex text.[i] then digits (i + 1) else i in
  let digits = digits 0 in
  let more = String.sub text digits (n - digits) in
  if digits = 0 || not (more = "" || String.starts_with ~prefix:";" (String.trim more)) then bad "bad chunk size";
  if digits > 15 then raise (Body.Refused (413, "a chunk with more bytes than there are numbers"));
  int_of_string ("0x" ^ String.sub text 0 digits)

let rec trailers t ~at_most =
  match line t with
  | "" -> ()
  | text -> if String.length text > at_most then bad "too much behind the last chunk" else trailers t ~at_most:(at_most - String.length text)

let too_much t = raise (Body.Refused (413, Printf.sprintf "a body has at most %d bytes here" t.at_most))

(* One that says how long it is, is refused before anything of it is read. *)
let check t = if t.left > t.at_most then too_much t

(* So many bytes of it as there are, one at least. What is not in the buffer goes to its place at once. *)
let rec read t into =
  if t.ended then raise End_of_file
  else if t.left = 0 then begin
    (match size (line t) with
     | 0 -> trailers t ~at_most:longest_line; t.ended <- true
     | n -> if n > t.at_most - t.read then too_much t; t.left <- n);
    read t into
  end
  else begin
    let room = Cstruct.sub into 0 (min t.left (Cstruct.length into)) in
    let from_buffer () =
      let n = min (Eio.Buf_read.buffered_bytes t.buffer) (Cstruct.length room) in
      Cstruct.blit (Eio.Buf_read.peek t.buffer) 0 room 0 n;
      Eio.Buf_read.consume t.buffer n;
      n
    in
    let n =
      match t.flow with
      | Some flow when Eio.Buf_read.buffered_bytes t.buffer = 0 && Cstruct.length room >= 4096 -> wait_for t (fun () -> Eio.Flow.single_read flow room)
      | _ -> need t 1; from_buffer ()
    in
    t.left <- t.left - n;
    t.read <- t.read + n;
    if t.left = 0 then if not t.in_chunks then t.ended <- true else if line t <> "" then bad "a chunk that is longer than its size";
    n
  end

let source t = check t; Body.from (read t)
(* a body of these bytes that is taken in pieces of [room], from a client that sends [at_a_time] *)
let%fixture streamed ?(at_most = max_int) ?(room = 10_000) ~at_a_time framing sent =
  let left = ref sent in
  let client = Body.from (fun into ->
      if !left = "" then raise End_of_file;
      let n = min (min at_a_time (String.length !left)) (Cstruct.length into) in
      Cstruct.blit_from_string !left 0 into 0 n;
      left := String.sub !left n (String.length !left - n);
      n)
  in
  let r = Eio.Buf_read.of_flow client ~max_size:100_000 in
  let t = make ~flow:client ~patience:Patience.none ~at_most ~go_ahead:None r framing in
  let text = Buffer.create 100 and piece = Cstruct.create room in
  let rec go source = match Eio.Flow.single_read source piece with n -> Buffer.add_string text (Cstruct.to_string piece ~len:n); go source | exception End_of_file -> () in
  match go (source t) with () -> Ok (Buffer.contents text, Eio.Buf_read.take_all r) | exception Body.Refused (status, _) -> Error status

let%fixture in_chunks parts = String.concat "" (List.map (fun part -> Printf.sprintf "%x\r\n%s\r\n" (String.length part) part) parts) ^ "0\r\n\r\n"

let%prop "however it is cut, a body comes as it was, and what is behind it stays" [@count 300] =
 fun (parts : string list) (room : int) (at_a_time : int) ->
  let parts = List.filter (( <> ) "") parts and room = 1 + (abs room mod 9000) and at_a_time = 1 + (abs at_a_time mod 9000) in
  let body = String.concat "" parts in
  let next = "GET / HTTP/1.1\r\n" in
  streamed ~room ~at_a_time (if body = "" then Nothing else Length (String.length body)) (body ^ next) = Ok (body, next)
  && streamed ~room ~at_a_time Chunks (in_chunks parts ^ next) = Ok (body, next)

let%test_unit "a stream has its limit, too" =
  let large = String.make 100_000 'x' in
  let is what expected got = Hunt_unit.check what (got = expected) in
  is "as much as it may" (Ok (large, "")) (streamed ~at_most:100_000 ~at_a_time:7_000 (Length 100_000) large);
  is "more, and it says so" (Error 413) (streamed ~at_most:99_999 ~at_a_time:7_000 (Length 100_000) large);
  is "more, and it does not" (Error 413) (streamed ~at_most:99_999 ~at_a_time:7_000 Chunks (in_chunks [ String.make 60_000 'x'; String.make 40_000 'x' ]));
  is "one that ends too early" (Error 400) (streamed ~at_a_time:7_000 (Length 100_001) large)

let whole t =
  check t;
  if t.ended then ""
  else if (not t.in_chunks) && t.left <= Eio.Buf_read.buffered_bytes t.buffer then begin
    t.ended <- true;
    Eio.Buf_read.take t.left t.buffer
  end
  else begin
    let text = Buffer.create (min 65536 (max 1024 t.left)) and piece = Cstruct.create (if t.in_chunks then 16384 else min t.left 65536) in
    let rec go () =
      match read t piece with
      | n -> Buffer.add_string text (Cstruct.to_string piece ~len:n); go ()
      | exception End_of_file -> Buffer.contents text
    in
    go ()
  end

let ended t = t.ended

(* a client that still waits for a word whether it may send has sent nothing *)
let is_nearly_over t = t.ended || ((not t.in_chunks) && t.left <= 4 * pace && t.go_ahead = None)

let pass_over t =
  if not t.ended then
    let nowhere = Cstruct.create 4096 in
    try while true do ignore (read t nowhere) done with End_of_file -> ()

(* a request as it is read: its head, how its body is told, and that *)
let%fixture read_whole ?(go_ahead = ignore) ~patience r =
  let refused status why = match status with 408 -> `Too_slow why | 413 | 431 -> `Too_large why | _ -> `Bad_request why in
  match Request_head.read ~patience r (Http_parse.make_out ()) with
  | End | Http2 -> `End
  | Refused (status, why) -> refused status why
  | Head head -> (
    let go_ahead = if Headers.has_token head.headers "expect" "100-continue" then Some go_ahead else None in
    match whole (make ~patience ~at_most:(8 * 1024 * 1024) ~go_ahead r (framing ~version:head.version head.headers)) with
    | body -> `Req body
    | exception Body.Refused (status, why) -> refused status why)

let%fixture parse ?continue s = read_whole ?go_ahead:continue ~patience:Patience.none (Eio.Buf_read.of_string s)
let%fixture body_of = function `Req body -> Some body | _ -> None
let%fixture is_bad = function `Bad_request _ -> true | _ -> false

let%test "GET no body"               = body_of (parse "GET / HTTP/1.1\r\nHost: a\r\n\r\n") = Some ""
let%test "content-length body"       = body_of (parse "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nHello") = Some "Hello"
let%test "chunked body decoded"      = body_of (parse "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHello\r\n6\r\n World\r\n0\r\n\r\n") = Some "Hello World"
let%test "chunk extension tolerated" = body_of (parse "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n3;x=1\r\nabc\r\n0\r\n\r\n") = Some "abc"
let%test "CL + TE rejected as smuggling" = is_bad (parse "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\nHello")
let%test_unit "a client is told to go on once its body is needed, and is not there" =
  let told ?(body = "") headers =
    let times = ref 0 in
    let request = parse ~continue:(fun () -> incr times) ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "Content-Length: 2\r\n\r\n" ^ body) in
    (!times, body_of request)
  in
  Hunt_unit.check "it waits" (told "Expect: 100-continue\r\n" = (1, None));
  Hunt_unit.check "it has sent it already" (told "Expect: 100-continue\r\n" ~body:"hi" = (0, Some "hi"));
  Hunt_unit.check "it does not ask" (told "" = (0, None))

let%test "malformed request line"    = is_bad (parse "GARBAGE\r\n\r\n")

let%test_unit "what a proxy could read in another way is refused" =
  let body headers rest = parse ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n" ^ rest) in
  let refused what headers rest = Hunt_unit.check what (is_bad (body headers rest)) in
  let chunked = "Transfer-Encoding: chunked" in
  Hunt_unit.check "a length and chunks are fine" (body_of (body "Content-Length: 05" "Hello") = Some "Hello" && body_of (body chunked "5\r\nHello\r\n0\r\n\r\n") = Some "Hello");
  refused "two lengths" "Content-Length: 5\r\nContent-Length: 0" "Hello";
  refused "the same one twice" "Content-Length: 5\r\nContent-Length: 5" "Hello";
  refused "two encodings" (chunked ^ "\r\nTransfer-Encoding: identity") "5\r\nHello\r\n0\r\n\r\n";
  refused "a blank before the colon" "Content-Length : 5" "Hello";
  Hunt_unit.check "chunks before HTTP/1.1" (is_bad (parse ("POST /x HTTP/1.0\r\n" ^ chunked ^ "\r\n\r\n0\r\n\r\n")));
  List.iter (fun v -> refused ("a length of " ^ v) ("Content-Length: " ^ v) "Hello") [ "+5"; "0x5"; "1_0"; "5, 5"; "-1" ];
  List.iter (fun v -> refused ("an encoding " ^ v) ("Transfer-Encoding: " ^ v) "5\r\nHello\r\n0\r\n\r\n") [ "xchunked"; "gzip, chunked"; "identity" ];
  List.iter (fun v -> refused ("a chunk of " ^ v) chunked (v ^ "\r\nHello\r\n0\r\n\r\n")) [ "0_5"; "0x5"; "-5"; "+5"; " 5"; "5 "; ""; "3"; "5;a\nb"; "5;a\rb"; "5;\000" ];
  List.iter (fun (what, chunks) -> refused what chunked chunks)
    [ ("a size that ends with LF alone", "5\nHello\r\n0\r\n\r\n"); ("a chunk that does", "5\r\nHello\n0\r\n\r\n"); ("one that ends with something else", "5\r\nHelloXX0\r\n\r\n");
      ("an end that does", "5\r\nHello\r\n0\n\n"); ("a line behind it that does", "5\r\nHello\r\n0\r\nSum: 1\nX: 2\r\n\r\n") ];
  Hunt_unit.check "what is said beside a size, and behind the last" (body_of (body chunked "5 ; a=\"b c\"\r\nHello\r\n0;z\r\nSum: 1\r\n\r\n") = Some "Hello");
  refused "one that is cut short" chunked "5\r\nHel";
  Hunt_unit.check "too much" (match (body "Content-Length: 99999999999999999999" "", body chunked "7fffffffffffffff\r\n", body chunked "10000000000000005\r\n") with `Too_large _, `Too_large _, `Too_large _ -> true | _ -> false)

let%test_unit "a request says which host it is for, and once" =
  let ask version hosts = parse ("GET / " ^ version ^ "\r\n" ^ String.concat "" (List.map (Printf.sprintf "Host: %s\r\n") hosts) ^ "\r\n") in
  Hunt_unit.check "one" (body_of (ask "HTTP/1.1" [ "a" ]) = Some "");
  Hunt_unit.check "none" (is_bad (ask "HTTP/1.1" []));
  Hunt_unit.check "two" (is_bad (ask "HTTP/1.1" [ "a"; "b" ]) && is_bad (ask "HTTP/1.0" [ "a"; "a" ]));
  Hunt_unit.check "none before HTTP/1.1" (body_of (ask "HTTP/1.0" []) = Some "")
