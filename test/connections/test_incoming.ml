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

(* what is read of a client that sends each part so many seconds after the one before, and then nothing more; and when, with a timeout
   of thirty seconds *)
let sent parts =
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
  let request = read_ ~patience:(Patience.make (timeout 30.) ~seconds:30. ~now) r in
  let what = match request with Req body -> `Request (String.length body) | Conn_eof -> `End | Too_slow _ -> `Too_slow | Bad_request _ | Too_large _ -> `Bad in
  (what, now ())

let every seconds part n = List.init n (fun _ -> (seconds, part))
let post headers = (0., "POST /x HTTP/1.1\r\nHost: a\r\n" ^ headers ^ "\r\n\r\n")

let%test "one that says nothing is let go without a word" = sent [] = (`End, 30.)
let%test "a request may begin late, and still has time for its head" = sent [ (29., "GET / HTTP/1.1\r\n"); (29., "Host: a\r\n\r\n") ] = (`Request 0, 58.)
let%test "a head that comes letter by letter gets no longer than one that does not come" = sent ((0., "GET /") :: every 1. "a" 100) = (`Too_slow, 30.)
let%test "a large body may take as long as it does while it goes on" = sent (post "Content-Length: 1000000" :: every 25. (String.make 20_000 'x') 50) = (`Request 1_000_000, 1250.)
let%test "one that trickles is not waited for" = sent (post "Content-Length: 1000000" :: every 1. "xxxx" 1000) = (`Too_slow, 30.)
let%test "nor one that does not come" = sent [ post "Content-Length: 5" ] = (`Too_slow, 30.)
let%test "chunks may take as long while they go on" =
  sent ((post "Transfer-Encoding: chunked" :: every 25. ("4e20\r\n" ^ String.make 20_000 'x' ^ "\r\n") 50) @ [ (0., "0\r\n\r\n") ]) = (`Request 1_000_000, 1250.)
let%test "small ones that trickle are not waited for" = sent (post "Transfer-Encoding: chunked" :: every 1. "1\r\nx\r\n" 1000) = (`Too_slow, 30.)
