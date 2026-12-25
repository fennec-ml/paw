(* Sse. *)
open Sse

let%test "plain data event" = to_wire (data "hello") = "data: hello\n\n"
let%test "named event with id" = to_wire (data ~event:"tick" ~id:"7" "x") = "event: tick\nid: 7\ndata: x\n\n"
let%test "multi-line data is one data: per line" = to_wire (data "a\nb") = "data: a\ndata: b\n\n"
let%test "CRLF payload doesn't leak a CR" = to_wire (data "a\r\nb") = "data: a\ndata: b\n\n"
let%test "whatever stands in a field, it begins no other one" =
  to_wire (data ~event:"a\ndata: b" ~id:"1\r\n\r\nid: 2" "x\revent: y\n") = "event: a data: b\nid: 1    id: 2\ndata: x\ndata: event: y\ndata: \n\n"
  && to_wire (comment "a\ndata: b") = ": a\n: data: b\n\n"
let%test "retry hint" = to_wire (data ~retry:3000 "x") = "retry: 3000\ndata: x\n\n"
let%test "comment keepalive" = to_wire (comment "ping") = ": ping\n\n"

let%test "stream sets the event-stream content type and answers" =
  let c = stream (Conn.make (Http.make_request ~meth:Http.GET ~path:"/events" ())) (fun ~push:_ -> ()) in
  match Conn.stream c with Some (Conn.Chunked (ct, _)) -> ct = "text/event-stream" | _ -> false
let%test "when nothing happens a comment goes out, and not between events [budget 500ms: waits for three]" =
  let produce =
    match Conn.stream (stream ~quiet:0.02 (Conn.make (Http.make_request ~meth:Http.GET ~path:"/events" ())) (fun ~push -> push (data "one"); Eio_unix.sleep 0.15; push (data "two"))) with
    | Some (Conn.Chunked (_, produce)) -> produce
    | _ -> ignore
  in
  let sent = ref [] in
  Eio_main.run (fun _ -> produce (fun s -> sent := s :: !sent));
  match List.rev !sent with
  | "data: one\n\n" :: rest -> (
    match List.rev rest with
    | "data: two\n\n" :: (_ :: _ as between) -> List.for_all (( = ) ": \n\n") between
    | _ -> false)
  | _ -> false
let%test "stream marks cache-control no-cache" =
  let c = stream (Conn.make (Http.make_request ~meth:Http.GET ~path:"/events" ())) (fun ~push:_ -> ()) in
  Headers.get (Conn.resp_skeleton c).Http.headers "cache-control" = Some "no-cache"
