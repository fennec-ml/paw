(* Forms with files in them: parts with a line between them that is in none of them, and each with headers of its own (RFC 7578). *)

type incoming = { name : string; filename : string option; content_type : string; body : Body.source }

type part = { name : string; filename : string option; content_type : string; data : string }

(* Where [sep] begins in [s]: at [from] or later, and at its end no further than [until]. *)
let find s sep ~from ~until =
  let m = String.length sep in
  let rec is_there i k = k = m || (String.unsafe_get s (i + k) = String.unsafe_get sep k && is_there i (k + 1)) in
  let rec go from =
    match String.index_from_opt s from sep.[0] with
    | Some i when i + m <= until -> if is_there i 1 then Some i else go (i + 1)
    | _ -> None
  in
  go from

(* the parts between semicolons; one in quotes belongs to its value *)
let parts v =
  let b = Buffer.create 32 and quoted = ref false and before = ref [] in
  let ends () = before := Buffer.contents b :: !before; Buffer.clear b in
  String.iteri
    (fun i c ->
      if c = '"' && not (i > 0 && v.[i - 1] = '\\') then quoted := not !quoted;
      if c = ';' && not !quoted then ends () else Buffer.add_char b c)
    v;
  ends ();
  List.rev !before

(* A browser writes a quote and the ends of a line in a name so, and nothing else; curl has a backslash before a quote. *)
let meant value =
  let with_sign s (written, sign) =
    let until = String.length s in
    let rec pieces from found =
      match find s written ~from ~until with
      | Some i -> pieces (i + String.length written) (String.sub s from (i - from) :: found)
      | None -> List.rev (String.sub s from (until - from) :: found)
    in
    String.concat sign (pieces 0 [])
  in
  List.fold_left with_sign value [ ({|\"|}, {|"|}); ("%22", {|"|}); ("%0D", "\r"); ("%0A", "\n") ]

(* what such a line says, as its [name] *)
let said v key =
  List.find_map
    (fun part ->
      match String.index_opt part '=' with
      | Some i when String.lowercase_ascii (String.trim (String.sub part 0 i)) = key ->
        let value = String.trim (String.sub part (i + 1) (String.length part - i - 1)) in
        let n = String.length value in
        Some (meant (if n >= 2 && value.[0] = '"' && value.[n - 1] = '"' then String.sub value 1 (n - 2) else value))
      | _ -> None)
    (parts v)

(* A client can say any name, also one with steps up, and some once sent the whole path on their own disk. *)
let own_name name =
  let last by s = List.hd (List.rev (String.split_on_char by s)) in
  match String.of_seq (Seq.filter (fun c -> c >= ' ' && c <> '\127') (String.to_seq (last '/' (last '\\' name)))) with
  | "." | ".." -> ""
  | name -> name

let is_form content_type = String.starts_with ~prefix:"multipart/form-data" (String.lowercase_ascii content_type)

(* It has a limit (RFC 2046 §5.1.1), and it is looked for in all that was sent. One with the end of a line in it would be found nowhere. *)
let is_boundary text = text <> "" && String.length text <= 70 && String.for_all (fun c -> c >= ' ' && c <> '\127') text

let boundary_of_content_type content_type = match said content_type "boundary" with Some text when is_boundary text -> Some text | _ -> None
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

(* What the lines say that stand before a part: field, file and type. One that says no field is no part. *)
let described lines =
  let headers =
    List.filter_map
      (fun line -> Option.map (fun i -> (String.trim (String.sub line 0 i), String.trim (String.sub line (i + 1) (String.length line - i - 1)))) (String.index_opt line ':'))
      lines
  in
  let said key = Option.bind (Headers.get headers "content-disposition") (fun line -> said line key) in
  Option.map (fun name -> (name, Option.map own_name (said "filename"), Option.value (Headers.get headers "content-type") ~default:"text/plain")) (said "name")

(* What stands between two of the lines with the boundary: a part has lines that say what it is, an empty one, and its text. One
   without an empty line has no text. *)
let part body ~from ~until =
  let ends, begins = match find body "\r\n\r\n" ~from ~until with Some i -> (i, i + 4) | None -> (until, until) in
  Option.map
    (fun (name, filename, content_type) -> { name; filename; content_type; data = String.sub body begins (until - begins) })
    (described (String.split_on_char '\n' (String.sub body from (ends - from))))

(* The boundary counts where a line begins with it, and the end of the line before belongs to it. So what is looked for begins with a sign
   that it has only once: letters that nearly are it are looked at twice at the most. *)
let parse ~boundary body =
  let line = "\r\n--" ^ boundary and n = String.length body in
  let m = String.length line in
  let rec parts from found =
    if from + 2 <= n && body.[from] = '-' && body.[from + 1] = '-' then found (* the last one *)
    else
      match find body line ~from ~until:n with
      | Some until -> parts (until + m) (part body ~from ~until :: found)
      | None -> part body ~from ~until:n :: found
  in
  let found =
    if not (is_boundary boundary) then []
    else if String.starts_with ~prefix:("--" ^ boundary) body then parts (m - 2) []
    else match find body line ~from:0 ~until:n with Some i -> parts (i + m) [] | None -> []
  in
  List.filter_map Fun.id (List.rev found)

let%fixture test_body () =
  String.concat ""
    [ "--X\r\n";
      "Content-Disposition: form-data; name=\"title\"\r\n\r\n";
      "Hello World\r\n";
      "--X\r\n";
      "Content-Disposition: form-data; name=\"upload\"; filename=\"a.txt\"\r\n";
      "Content-Type: text/plain\r\n\r\n";
      "file\r\ncontents\r\n";
      "--X--\r\n" ]

let%test "parse two parts"      = List.length (parse ~boundary:"X" (test_body ())) = 2

let%test_unit "parse field part" =
  match parse ~boundary:"X" (test_body ()) with
  | field :: _ ->
    Hunt_unit.check "field name"        (field.name = "title");
    Hunt_unit.check "field no filename"  (field.filename = None);
    Hunt_unit.check "field data"         (field.data = "Hello World")
  | _ -> Hunt_unit.check "expected parts" false

let%test_unit "parse file part" =
  match parse ~boundary:"X" (test_body ()) with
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
let%test "field name is title"       = (match parse ~boundary:"X" (test_body ()) with f :: _ -> f.name = "title" | _ -> false)

let%test "field has no filename"     = (match parse ~boundary:"X" (test_body ()) with f :: _ -> f.filename = None | _ -> false)
let%test "field default content-type" = (match parse ~boundary:"X" (test_body ()) with f :: _ -> f.content_type = "text/plain" | _ -> false)
let%test "file filename is a.txt"    = (match parse ~boundary:"X" (test_body ()) with _ :: f :: _ -> f.filename = Some "a.txt" | _ -> false)
let%test "file data preserves CRLF"  = (match parse ~boundary:"X" (test_body ()) with _ :: f :: _ -> f.data = "file\r\ncontents" | _ -> false)

(* the same while it comes in *)

let wrong why = raise (Body.Refused (400, "multipart/form-data: " ^ why))

(* so much is read at once, and the lines before a part may be so long *)
let room = 0x10000

(* What comes up to the next [line], which is taken away with it. *)
let until line r =
  let m = String.length line and is_over = ref false in
  let read into =
    if !is_over then raise End_of_file;
    (* the first place where the line stands, or may still turn out to *)
    let rec next () =
      let there = Eio.Buf_read.peek r in
      let n = min (Cstruct.length there) (Cstruct.length into + m) in
      let rec is_there at k = k = m || at + k = n || (Cstruct.get_char there (at + k) = line.[k] && is_there at (k + 1)) in
      let rec search from =
        match Bigstringaf.memchr there.buffer (there.off + from) line.[0] (n - from) with
        | -1 -> n
        | i -> if is_there (i - there.off) 1 then i - there.off else search (i - there.off + 1)
      in
      let safe = min (search 0) (Cstruct.length into) in
      if safe > 0 then begin
        Cstruct.blit there 0 into 0 safe;
        Eio.Buf_read.consume r safe;
        safe
      end
      else if n >= m then begin
        Eio.Buf_read.consume r m;
        is_over := true;
        raise End_of_file
      end
      else
        match Eio.Buf_read.ensure r (Cstruct.length there + 1) with () -> next () | exception End_of_file -> wrong "it ends in the middle"
    in
    next ()
  in
  Body.from read

let rec pass_over source nowhere = match Eio.Flow.single_read source nowhere with _ -> pass_over source nowhere | exception End_of_file -> ()

let each ~boundary source f =
  if not (is_boundary boundary) then wrong "it needs a boundary of 1 to 70 characters";
  let r = Eio.Buf_read.of_flow source ~initial_size:room ~max_size:room and nowhere = Cstruct.create 0x4000 in
  let line = "\r\n--" ^ boundary in
  let first = "--" ^ boundary in
  let lines_of read =
    match read () with lines -> lines | exception End_of_file -> wrong "it ends in the middle" | exception Eio.Buf_read.Buffer_limit_exceeded -> wrong "a line is too long"
  in
  let rec lines found left =
    match Eio.Buf_read.line r with
    | "" -> List.rev found
    | line when left > String.length line -> lines (line :: found) (left - String.length line)
    | _ -> wrong "what it says of a part is too long"
  in
  let rec parts () =
    if lines_of (fun () -> Eio.Buf_read.take 2 r) <> "--" then begin
      let what = lines_of (fun () -> lines [] room) in
      let body = until line r in
      Option.iter (fun (name, filename, content_type) -> f { name; filename; content_type; body }) (described what);
      pass_over body nowhere;
      parts ()
    end
  in
  (match Eio.Buf_read.ensure r (String.length first) with () -> () | exception End_of_file -> wrong "it ends before it begins");
  if Cstruct.to_string (Eio.Buf_read.peek r) ~len:(String.length first) = first then Eio.Buf_read.consume r (String.length first) else pass_over (until line r) nowhere;
  parts ()

(* as the network brings it, in pieces of any size *)
let%fixture in_pieces size text =
  let at = ref 0 in
  Body.from (fun into ->
      let n = min (min size (Cstruct.length into)) (String.length text - !at) in
      if n = 0 then raise End_of_file;
      Cstruct.blit_from_string text !at into 0 n;
      at := !at + n;
      n)

let%fixture streamed ?(piece = 7) ?(boundary = "X") text =
  let got = ref [] in
  each ~boundary (in_pieces piece text) (fun { name; filename; content_type; body } -> got := { data = Body.to_string body; name; filename; content_type } :: !got);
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
      List.map (fun p -> p.data) whole = texts && streamed ~piece ~boundary body = whole)

let%test_unit "what a handler leaves of a part is passed over" =
  let long = String.make 300_000 'x' in
  let field name text = Printf.sprintf "--X\r\nContent-Disposition: form-data; name=%s\r\n\r\n%s\r\n" name text in
  let names = ref [] in
  each ~boundary:"X" (in_pieces 100_000 ("before it\r\n" ^ field "a" long ^ "--X\r\nContent-Type: a/b\r\n\r\nno name\r\n" ^ field "b" long ^ "--X--and behind")) (fun part ->
      names := (part.name, if part.name = "b" then String.length (Body.to_string part.body) else 0) :: !names);
  Hunt_unit.check "both" (!names = [ ("b", 300_000); ("a", 0) ])

let%test_unit "a form that breaks off, or is none, is refused" =
  let whole = "--X\r\nContent-Disposition: form-data; name=a\r\n\r\ntext\r\n--X--" in
  let refused body = match streamed body with _ -> false | exception Body.Refused (400, _) -> true in
  Hunt_unit.check "whole" (List.length (streamed whole) = 1);
  for n = 0 to String.length whole - 1 do Hunt_unit.check (Printf.sprintf "%d bytes of it" n) (refused (String.sub whole 0 n)) done;
  Hunt_unit.check "no form" (refused "name=a&b=c");
  Hunt_unit.check "endless words about a part" (refused ("--X\r\n" ^ String.make 200_000 'x'));
  Hunt_unit.check "endless lines about a part" (refused ("--X\r\n" ^ String.concat "" (List.init 50_000 (fun _ -> "a: b\r\n"))))

let%test_unit "large files with nearly the boundary everywhere cost what they are long [budget 250ms: two million letters]" =
  let near = String.concat "" (List.init 28_000 (fun _ -> "\r\n" ^ String.make 71 '-' ^ "x")) and boundary = String.make 70 '-' in
  let body = "--" ^ boundary ^ "\r\nContent-Disposition: form-data; name=a\r\n\r\n" ^ near ^ "\r\n--" ^ boundary ^ "--\r\n" in
  match streamed ~piece:65536 ~boundary body with
  | [ { data; _ } ] -> Hunt_unit.check "all of it" (data = near)
  | _ -> Hunt_unit.check "one part" false
