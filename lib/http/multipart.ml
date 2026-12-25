(* multipart/form-data parsing (RFC 7578) — pure. A request body of this type is a
   sequence of parts separated by a boundary; each part has its own headers
   (Content-Disposition gives the field [name] and, for files, a [filename]) and a
   raw payload. Used for HTML form submissions that include file uploads. *)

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

(* What stands between two of the lines with the boundary: a part has lines that say what it is, an empty one, and its text. One
   without an empty line has no text. *)
let part body ~from ~until =
  let ends, begins = match find body "\r\n\r\n" ~from ~until with Some i -> (i, i + 4) | None -> (until, until) in
  let headers =
    List.filter_map
      (fun line -> Option.map (fun i -> (String.trim (String.sub line 0 i), String.trim (String.sub line (i + 1) (String.length line - i - 1)))) (String.index_opt line ':'))
      (String.split_on_char '\n' (String.sub body from (ends - from)))
  in
  let said key = Option.bind (Headers.get headers "content-disposition") (fun line -> said line key) in
  Option.map
    (fun name ->
      { name; filename = Option.map own_name (said "filename"); content_type = Option.value (Headers.get headers "content-type") ~default:"text/plain";
        data = String.sub body begins (until - begins) })
    (said "name")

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
