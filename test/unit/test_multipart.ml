(* Multipart. *)
open Multipart

let%test_unit "what is a boundary" =
  let is what expected = Hunt_unit.check_eq what ~show:(Option.value ~default:"none") ~expected ~got:(boundary_of_content_type ("multipart/form-data" ^ what)) in
  is "; boundary=X" (Some "X");
  is {|; charset=utf-8; Boundary="a; b"|} (Some "a; b");
  is "; boundary=*****" (Some "*****");
  is ("; boundary=" ^ String.make 70 '-') (Some (String.make 70 '-'));
  is ("; boundary=" ^ String.make 71 '-') None;
  is "; boundary=a\rb" None;
  is "; boundary=" None;
  is "" None

let _test_body =
  String.concat ""
    [ "--X\r\n";
      "Content-Disposition: form-data; name=\"title\"\r\n\r\n";
      "Hello World\r\n";
      "--X\r\n";
      "Content-Disposition: form-data; name=\"upload\"; filename=\"a.txt\"\r\n";
      "Content-Type: text/plain\r\n\r\n";
      "file\r\ncontents\r\n";
      "--X--\r\n" ]

let%test "parse two parts"      = List.length (parse ~boundary:"X" _test_body) = 2

let%test_unit "parse field part" =
  match parse ~boundary:"X" _test_body with
  | field :: _ ->
    Hunt_unit.check "field name"        (field.name = "title");
    Hunt_unit.check "field no filename"  (field.filename = None);
    Hunt_unit.check "field data"         (field.data = "Hello World")
  | _ -> Hunt_unit.check "expected parts" false

let%test_unit "parse file part" =
  match parse ~boundary:"X" _test_body with
  | _ :: file :: _ ->
    Hunt_unit.check "file name"         (file.name = "upload");
    Hunt_unit.check "file filename"      (file.filename = Some "a.txt");
    Hunt_unit.check "file content-type"  (file.content_type = "text/plain");
    Hunt_unit.check "file data"          (file.data = "file\r\ncontents")
  | _ -> Hunt_unit.check "expected two parts" false

let%test "parse empty body"     = parse ~boundary:"X" "" = []

let%test_unit "the boundary counts where a line begins with it, until the last one" =
  let field name text = Printf.sprintf "--X\r\nContent-Disposition: form-data; name=%s\r\n\r\n%s\r\n" name text in
  let got body = List.map (fun p -> (p.name, p.data)) (parse ~boundary:"X" body) in
  let is what body expected = Hunt_unit.check what (got body = expected) in
  is "in the middle of a line" (field "a" "one --X two\n--X" ^ "--X--") [ ("a", "one --X two\n--X") ];
  is "before the first" ("not a part\r\n" ^ field "a" "1" ^ "--X--") [ ("a", "1") ];
  is "behind the last" (field "a" "1" ^ "--X--\r\n" ^ field "b" "2") [ ("a", "1") ];
  is "no last one" (field "a" "1" ^ field "b" "2") [ ("a", "1"); ("b", "2\r\n") ];
  is "empty" (field "a" "" ^ "--X\r\nContent-Disposition: form-data; name=b\r\n\r\n--X--") [ ("a", ""); ("b", "") ]

(* Whoever sends it chooses the boundary and the text. The time of a test is limited, and these would take many times as long if the
   search began anew behind each letter, or ran on to the end for each part. *)
let%test_unit "a body that nearly is the boundary everywhere costs what it is long [budget 250ms: six million letters]" =
  let boundary = String.make 70 '-' and size = 2_000_000 in
  let full text = String.concat "" (List.init (size / String.length text) (fun _ -> text)) in
  let nothing what body = Hunt_unit.check what (parse ~boundary body = []) in
  nothing "nothing but hyphens" (String.make size '-');
  nothing "lines that lack one" (full ("\r\n" ^ String.make 71 '-' ^ "x"));
  nothing "parts with nothing in them" (full ("\r\n--" ^ boundary))

let%test_unit "a file has its own name, whatever is in it and whatever the client makes of it" =
  let sent filename =
    match parse ~boundary:"X" (Printf.sprintf "--X\r\nContent-Disposition: form-data; name=\"cv; mine\"; filename=%s\r\n\r\ndata\r\n--X--\r\n" filename) with
    | [ { name = "cv; mine"; filename; data = "data"; _ } ] -> filename
    | _ -> Some "no such part"
  in
  let is what filename expected = Hunt_unit.check_eq what ~show:(Option.value ~default:"none") ~expected:(Some expected) ~got:(sent filename) in
  is "a semicolon" {|"report; final=1.pdf"|} "report; final=1.pdf";
  is "a quote of a browser's" {|"say %22hi%22 100%25.txt"|} {|say "hi" 100%25.txt|};
  is "a quote of curl's" {|"say \"hi\".txt"|} {|say "hi".txt|};
  is "without quotes" "notes.txt" "notes.txt";
  is "none was chosen" {|""|} "";
  is "steps" {|"../../etc/cron.d/x"|} "x";
  is "nothing but a step" {|"a/.."|} "";
  is "a whole path" {|"C:\Users\fox\cv.pdf"|} "cv.pdf";
  is "signs that nobody sees" "\"a\000b\127.txt%0D%0Ax\"" "ab.txtx"

(* robustness: a multipart body is attacker-controlled — parsing must never raise, for ANY
   boundary and ANY body (it always splits on "--"^boundary, so it also always terminates). *)
let%prop "parse never raises on arbitrary input" = fun (boundary : string) (body : string) ->
  ignore (parse ~boundary body); true

(* promote sub-checks to standalone tests for fine-grained failure reporting *)
let%test "field name is title"       = (match parse ~boundary:"X" _test_body with f :: _ -> f.name = "title" | _ -> false)
let%test "field has no filename"     = (match parse ~boundary:"X" _test_body with f :: _ -> f.filename = None | _ -> false)
let%test "field default content-type" = (match parse ~boundary:"X" _test_body with f :: _ -> f.content_type = "text/plain" | _ -> false)
let%test "file filename is a.txt"    = (match parse ~boundary:"X" _test_body with _ :: f :: _ -> f.filename = Some "a.txt" | _ -> false)
let%test "file data preserves CRLF"  = (match parse ~boundary:"X" _test_body with _ :: f :: _ -> f.data = "file\r\ncontents" | _ -> false)

(* as the network brings it, in pieces of any size *)
let in_pieces_ size text =
  let at = ref 0 in
  Body.from (fun into ->
      let n = min (min size (Cstruct.length into)) (String.length text - !at) in
      if n = 0 then raise End_of_file;
      Cstruct.blit_from_string text !at into 0 n;
      at := !at + n;
      n)

let streamed_ ?(piece = 7) ?(boundary = "X") text =
  let got = ref [] in
  each ~boundary (in_pieces_ piece text) (fun { name; filename; content_type; body } -> got := { data = Body.to_string body; name; filename; content_type } :: !got);
  List.rev !got

let%prop "read as it comes it is the same as read at once" =
  let open Hunt_prop in
  let text = Gen.(map (String.concat "") (list_size (int_range 0 8) (oneof_list [ "a"; "\r"; "\n"; "\r\n"; "-"; "--"; "\r\n--"; "\r\n--X"; "X"; "hare" ]))) in
  forall ~print:Print.(pair (list string) int) Gen.(pair (list_size (int_range 0 4) text) (int_range 1 40)) (fun (texts, piece) ->
      (* what stands in a text may not be the boundary, as whoever writes a form sees to *)
      let boundary = "X-of-the-form" in
      let part i text = Printf.sprintf "--%s\r\nContent-Disposition: form-data; name=f%d; filename=\"%d.txt\"\r\nContent-Type: a/b\r\n\r\n%s\r\n" boundary i i text in
      let body = String.concat "" (List.mapi part texts) ^ "--" ^ boundary ^ "--\r\n" in
      let whole = parse ~boundary body in
      List.map (fun p -> p.data) whole = texts && streamed_ ~piece ~boundary body = whole)

let%test_unit "what a handler leaves of a part is passed over" =
  let long = String.make 300_000 'x' in
  let field name text = Printf.sprintf "--X\r\nContent-Disposition: form-data; name=%s\r\n\r\n%s\r\n" name text in
  let names = ref [] in
  each ~boundary:"X" (in_pieces_ 100_000 ("before it\r\n" ^ field "a" long ^ "--X\r\nContent-Type: a/b\r\n\r\nno name\r\n" ^ field "b" long ^ "--X--and behind")) (fun part ->
      names := (part.name, if part.name = "b" then String.length (Body.to_string part.body) else 0) :: !names);
  Hunt_unit.check "both" (!names = [ ("b", 300_000); ("a", 0) ])

let%test_unit "a form that breaks off, or is none, is refused" =
  let whole = "--X\r\nContent-Disposition: form-data; name=a\r\n\r\ntext\r\n--X--" in
  let refused body = match streamed_ body with _ -> false | exception Body.Refused (400, _) -> true in
  Hunt_unit.check "whole" (List.length (streamed_ whole) = 1);
  for n = 0 to String.length whole - 1 do Hunt_unit.check (Printf.sprintf "%d bytes of it" n) (refused (String.sub whole 0 n)) done;
  Hunt_unit.check "no form" (refused "name=a&b=c");
  Hunt_unit.check "endless words about a part" (refused ("--X\r\n" ^ String.make 200_000 'x'));
  Hunt_unit.check "endless lines about a part" (refused ("--X\r\n" ^ String.concat "" (List.init 50_000 (fun _ -> "a: b\r\n"))))

let%test_unit "large files with nearly the boundary everywhere cost what they are long [budget 250ms: two million letters]" =
  let near = String.concat "" (List.init 28_000 (fun _ -> "\r\n" ^ String.make 71 '-' ^ "x")) and boundary = String.make 70 '-' in
  let body = "--" ^ boundary ^ "\r\nContent-Disposition: form-data; name=a\r\n\r\n" ^ near ^ "\r\n--" ^ boundary ^ "--\r\n" in
  match streamed_ ~piece:65536 ~boundary body with
  | [ { data; _ } ] -> Hunt_unit.check "all of it" (data = near)
  | _ -> Hunt_unit.check "one part" false
