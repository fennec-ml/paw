(* Incoming, behind Request_head. *)
open Incoming

(* a request as it is read: its head, how its body is told, and that *)
type read = Req of string | Bad_request of string | Too_large of string | Too_slow of string | Conn_eof

let read_ ?(go_ahead = ignore) ~patience r =
  let refused status why = match status with 408 -> Too_slow why | 413 | 431 -> Too_large why | _ -> Bad_request why in
  match Request_head.read ~patience r (Http_parse.make_out ()) with
  | End | Http2 -> Conn_eof
  | Refused (status, why) -> refused status why
  | Head head -> (
    let go_ahead = if Headers.has_token head.headers "expect" "100-continue" then Some go_ahead else None in
    match whole (make ~patience ~at_most:(8 * 1024 * 1024) ~go_ahead r (framing ~version:head.version head.headers)) with
    | body -> Req body
    | exception Body.Refused (status, why) -> refused status why)

let parse_ ?continue s = read_ ?go_ahead:continue ~patience:Patience.none (Eio.Buf_read.of_string s)
let body_of_ = function Req body -> Some body | _ -> None
let is_bad_ = function Bad_request _ -> true | _ -> false

let%test "GET no body"               = body_of_ (parse_ "GET / HTTP/1.1\r\nHost: a\r\n\r\n") = Some ""
let%test "content-length body"       = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\nHello") = Some "Hello"
let%test "chunked body decoded"      = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHello\r\n6\r\n World\r\n0\r\n\r\n") = Some "Hello World"
let%test "chunk extension tolerated" = body_of_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n3;x=1\r\nabc\r\n0\r\n\r\n") = Some "abc"
let%test "CL + TE rejected as smuggling" = is_bad_ (parse_ "POST /x HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\nHello")
let%test_unit "a client is told to go on once its body is needed, and is not there" =
  let told ?(body = "") headers =
    let times = ref 0 in
    let request = parse_ ~continue:(fun () -> incr times) ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "Content-Length: 2\r\n\r\n" ^ body) in
    (!times, body_of_ request)
  in
  Hunt_unit.check "it waits" (told "Expect: 100-continue\r\n" = (1, None));
  Hunt_unit.check "it has sent it already" (told "Expect: 100-continue\r\n" ~body:"hi" = (0, Some "hi"));
  Hunt_unit.check "it does not ask" (told "" = (0, None))

let%test "malformed request line"    = is_bad_ (parse_ "GARBAGE\r\n\r\n")

let%test_unit "what a proxy could read in another way is refused" =
  let body headers rest = parse_ ("POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n" ^ rest) in
  let refused what headers rest = Hunt_unit.check what (is_bad_ (body headers rest)) in
  let chunked = "Transfer-Encoding: chunked" in
  Hunt_unit.check "a length and chunks are fine" (body_of_ (body "Content-Length: 05" "Hello") = Some "Hello" && body_of_ (body chunked "5\r\nHello\r\n0\r\n\r\n") = Some "Hello");
  refused "two lengths" "Content-Length: 5\r\nContent-Length: 0" "Hello";
  refused "the same one twice" "Content-Length: 5\r\nContent-Length: 5" "Hello";
  refused "two encodings" (chunked ^ "\r\nTransfer-Encoding: identity") "5\r\nHello\r\n0\r\n\r\n";
  refused "a blank before the colon" "Content-Length : 5" "Hello";
  Hunt_unit.check "chunks before HTTP/1.1" (is_bad_ (parse_ ("POST /x HTTP/1.0\r\n" ^ chunked ^ "\r\n\r\n0\r\n\r\n")));
  List.iter (fun v -> refused ("a length of " ^ v) ("Content-Length: " ^ v) "Hello") [ "+5"; "0x5"; "1_0"; "5, 5"; "-1" ];
  List.iter (fun v -> refused ("an encoding " ^ v) ("Transfer-Encoding: " ^ v) "5\r\nHello\r\n0\r\n\r\n") [ "xchunked"; "gzip, chunked"; "identity" ];
  List.iter (fun v -> refused ("a chunk of " ^ v) chunked (v ^ "\r\nHello\r\n0\r\n\r\n")) [ "0_5"; "0x5"; "-5"; "+5"; " 5"; "5 "; ""; "3"; "5;a\nb"; "5;a\rb"; "5;\000" ];
  List.iter (fun (what, chunks) -> refused what chunked chunks)
    [ ("a size that ends with LF alone", "5\nHello\r\n0\r\n\r\n"); ("a chunk that does", "5\r\nHello\n0\r\n\r\n"); ("one that ends with something else", "5\r\nHelloXX0\r\n\r\n");
      ("an end that does", "5\r\nHello\r\n0\n\n"); ("a line behind it that does", "5\r\nHello\r\n0\r\nSum: 1\nX: 2\r\n\r\n") ];
  Hunt_unit.check "what is said beside a size, and behind the last" (body_of_ (body chunked "5 ; a=\"b c\"\r\nHello\r\n0;z\r\nSum: 1\r\n\r\n") = Some "Hello");
  refused "one that is cut short" chunked "5\r\nHel";
  Hunt_unit.check "too much" (match (body "Content-Length: 99999999999999999999" "", body chunked "7fffffffffffffff\r\n", body chunked "10000000000000005\r\n") with Too_large _, Too_large _, Too_large _ -> true | _ -> false)

let%test_unit "a request says which host it is for, and once" =
  let ask version hosts = parse_ ("GET / " ^ version ^ "\r\n" ^ String.concat "" (List.map (Printf.sprintf "Host: %s\r\n") hosts) ^ "\r\n") in
  Hunt_unit.check "one" (body_of_ (ask "HTTP/1.1" [ "a" ]) = Some "");
  Hunt_unit.check "none" (is_bad_ (ask "HTTP/1.1" []));
  Hunt_unit.check "two" (is_bad_ (ask "HTTP/1.1" [ "a"; "b" ]) && is_bad_ (ask "HTTP/1.0" [ "a"; "a" ]));
  Hunt_unit.check "none before HTTP/1.1" (body_of_ (ask "HTTP/1.0" []) = Some "")

(* what is read of a client that sends each part so many seconds after the one before, and then nothing more; and when, with a timeout
   of thirty seconds *)
let sent_ parts =
  Fast_clock.run @@ fun ~timeout ~sleep ~now ->
  let module Client = struct
    type t = (float * string) list ref
    let read_methods = []
    let single_read parts into =
      match !parts with
      | [] -> Eio.Fiber.await_cancel ()
      | (seconds, part) :: rest ->
        sleep seconds;
        let n = min (String.length part) (Cstruct.length into) in
        Cstruct.blit_from_string part 0 into 0 n;
        parts := if n = String.length part then rest else (0., String.sub part n (String.length part - n)) :: rest;
        n
  end in
  let r = Eio.Buf_read.of_flow (Eio.Resource.T (ref parts, Eio.Flow.Pi.source (module Client))) ~max_size:(16 * 1024 * 1024) in
  let request = read_ ~patience:{ Patience.timeout = timeout 30.; seconds = 30.; now } r in
  let what = match request with Req body -> `Request (String.length body) | Conn_eof -> `End | Too_slow _ -> `Too_slow | Bad_request _ | Too_large _ -> `Bad in
  (what, now ())

let every_ seconds part n = List.init n (fun _ -> (seconds, part))
let post_ headers = (0., "POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n")

let%test "one that says nothing is let go without a word" = sent_ [] = (`End, 30.)
let%test "a request may begin late, and still has time for its head" = sent_ [ (29., "GET / HTTP/1.1\r\n"); (29., "Host: a\r\n\r\n") ] = (`Request 0, 58.)
let%test "a head that comes letter by letter gets no longer than one that does not come" = sent_ ((0., "GET /") :: every_ 1. "a" 100) = (`Too_slow, 30.)
let%test "a large body may take as long as it does while it goes on" = sent_ (post_ "Content-Length: 1000000" :: every_ 25. (String.make 20_000 'x') 50) = (`Request 1_000_000, 1250.)
let%test "one that trickles is not waited for" = sent_ (post_ "Content-Length: 1000000" :: every_ 1. "xxxx" 1000) = (`Too_slow, 30.)
let%test "nor one that does not come" = sent_ [ post_ "Content-Length: 5" ] = (`Too_slow, 30.)
let%test "chunks may take as long while they go on" =
  sent_ ((post_ "Transfer-Encoding: chunked" :: every_ 25. ("4e20\r\n" ^ String.make 20_000 'x' ^ "\r\n") 50) @ [ (0., "0\r\n\r\n") ]) = (`Request 1_000_000, 1250.)
let%test "small ones that trickle are not waited for" = sent_ (post_ "Transfer-Encoding: chunked" :: every_ 1. "1\r\nx\r\n" 1000) = (`Too_slow, 30.)

(* a body of these bytes that is taken in pieces of [room], from a client that sends [at_a_time] *)
let streamed ?(at_most = max_int) ?(room = 10_000) ~at_a_time framing sent =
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

let in_chunks parts = String.concat "" (List.map (fun part -> Printf.sprintf "%x\r\n%s\r\n" (String.length part) part) parts) ^ "0\r\n\r\n"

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
