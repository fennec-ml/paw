(* multipart/form-data parsing (RFC 7578) — pure. A request body of this type is a
   sequence of parts separated by a boundary; each part has its own headers
   (Content-Disposition gives the field [name] and, for files, a [filename]) and a
   raw payload. Used for HTML form submissions that include file uploads. *)

type incoming = { name : string; filename : string option; content_type : string; body : Body.source }

type part = {
  name : string;             (* the form field name *)
  filename : string option;  (* present for file parts *)
  content_type : string;     (* the part's Content-Type (default text/plain) *)
  data : string;             (* the raw payload bytes *)
}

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

(* ---- the same while it comes in ---- *)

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
