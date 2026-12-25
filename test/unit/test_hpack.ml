(* Hpack. *)
open Hpack

let bytes_ hex =
  let hex = String.concat "" (String.split_on_char ' ' hex) in
  String.init (String.length hex / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

let%test_unit "the examples of the RFC, one after the other on a connection" =
  let run what blocks =
    let t = table () in
    List.iteri (fun i (hex, headers) -> Hunt_unit.check (Printf.sprintf "%s, %d" what (i + 1)) (read t ~at_most:10_000 (bytes_ hex) = Some headers)) blocks
  in
  let first = [ (":method", "GET"); (":scheme", "http"); (":path", "/"); (":authority", "www.example.com") ] in
  let second = first @ [ ("cache-control", "no-cache") ] in
  let third = [ (":method", "GET"); (":scheme", "https"); (":path", "/index.html"); (":authority", "www.example.com"); ("custom-key", "custom-value") ] in
  run "C.3, in letters"
    [ ("8286 8441 0f77 7777 2e65 7861 6d70 6c65 2e63 6f6d", first); ("8286 84be 5808 6e6f 2d63 6163 6865", second);
      ("8287 85bf 400a 6375 7374 6f6d 2d6b 6579 0c63 7573 746f 6d2d 7661 6c75 65", third) ];
  run "C.4, packed" [ ("8286 8441 8cf1 e3c2 e5f2 3a6b a0ab 90f4 ff", first); ("8286 84be 5886 a8eb 1064 9cbf", second); ("8287 85bf 4088 25a8 49e9 5ba9 7d7f 8925 a849 e95b b8e8 b4bf", third) ]

let%test_unit "what cannot be read ends it" =
  let wrong what hex = Hunt_unit.check_raises what (( = ) Wrong) (fun () -> ignore (read (table ()) ~at_most:1000 (bytes_ hex))) in
  wrong "the entry 0" "80";
  wrong "an entry that there is not" "be";
  wrong "a text without its end" "4005 6162";
  wrong "a number without its end" "ff";
  wrong "a number without an end" "ffff ffff ffff ff";
  wrong "too much to fill up the last byte" "0081 ffff 0161";
  wrong "the end of a text in the middle of it" "0084 ffff ffff 0161";
  wrong "what fills it up is not ones" "0081 1801 61";
  wrong "a table that is larger than ours" "3fe2 1f";
  wrong "another size of the table in the middle" "8220"

let%test "too many are none, but the table goes on" =
  let t = table () in
  let long = String.make 3000 'x' in
  let out = Buffer.create 100 and ours = table () in
  put ours out "x-long" (String.sub long 0 1000);
  let once = Buffer.contents out in
  let bomb = once ^ String.make 50_000 '\xbe' in
  read t ~at_most:64_000 bomb = None && read t ~at_most:64_000 "\xbe" = Some [ ("x-long", String.make 1000 'x') ]

let%prop "what one side writes the other one reads, whatever became of the table" = fun (blocks : (int * (int * string) list) list) ->
  let ours = table () and theirs = table () in
  let names = [| "etag"; "content-type"; "x-a"; "set-cookie"; "cache-control"; ":status"; "x-none"; "server" |] in
  List.for_all
    (fun (room, headers) ->
      let headers = List.map (fun (i, value) -> (names.(abs i land 7), value)) headers in
      let out = Buffer.create 100 in
      if room land 3 = 0 then put_room ours out ((room lsr 2) land 8191);
      List.iter (fun (name, value) -> put ours out name value) headers;
      read theirs ~at_most:max_int (Buffer.contents out) = Some headers && ours.size = theirs.size && ours.many = theirs.many)
    blocks

let%prop "packed letters come out again" = fun (text : string) ->
  let out = Buffer.create 100 in
  put_packed out text;
  Buffer.length out = packed_length text && unpacked (Buffer.contents out) ~from:0 ~length:(Buffer.length out) = text

let%prop "whatever comes, it is read or it is wrong" = fun (text : string) ->
  match read (table ()) ~at_most:1000 text with Some _ | None -> true | exception Wrong -> true

let%test "an answer like the one before takes a few bytes" =
  let t = table () in
  let block etag =
    let out = Buffer.create 100 in
    List.iter (fun (name, value) -> put t out name value)
      [ (":status", "200"); ("content-type", "text/html; charset=utf-8"); ("strict-transport-security", "max-age=63072000; includeSubDomains"); ("etag", etag); ("vary", "Accept-Encoding") ];
    Buffer.length out
  in
  let first = block "\"1\"" in
  first > 60 && block "\"2\"" < 12
