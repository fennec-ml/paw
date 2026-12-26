(* What an authority says is JSON (RFC 8259), and nothing else here reads any. So this is all of it, but only for reading, and no package
   comes with paw for it. *)

type t = Null | Bool of bool | Number of string | String of string | List of t list | Object of (string * t) list

exception Wrong

let parse text =
  let n = String.length text and at = ref 0 in
  let peek () = if !at < n then text.[!at] else raise Wrong in
  let next () = let c = peek () in incr at; c in
  let rec blank () = if !at < n then match text.[!at] with ' ' | '\t' | '\n' | '\r' -> incr at; blank () | _ -> () in
  let expect word value = String.iter (fun c -> if next () <> c then raise Wrong) word; value in
  let hex () =
    let digit () = match next () with '0' .. '9' as c -> Char.code c - 48 | 'a' .. 'f' as c -> Char.code c - 87 | 'A' .. 'F' as c -> Char.code c - 55 | _ -> raise Wrong in
    let a = digit () in let b = digit () in let c = digit () in let d = digit () in
    (a lsl 12) lor (b lsl 8) lor (c lsl 4) lor d
  in
  (* a letter behind the first 65536 is written as two halves, and half of one is none *)
  let rec letter b code =
    let add code = Buffer.add_utf_8_uchar b (if Uchar.is_valid code then Uchar.of_int code else Uchar.rep) in
    if code land 0xfc00 = 0xd800 && !at + 1 < n && text.[!at] = '\\' && text.[!at + 1] = 'u' then begin
      at := !at + 2;
      let low = hex () in
      if low land 0xfc00 = 0xdc00 then add (0x10000 + ((code land 0x3ff) lsl 10) + (low land 0x3ff)) else begin add code; letter b low end
    end
    else add code
  in
  let string () =
    let b = Buffer.create 32 in
    let rec go () =
      match next () with
      | '"' -> Buffer.contents b
      | '\\' ->
        (match next () with
         | ('"' | '\\' | '/') as c -> Buffer.add_char b c
         | 'b' -> Buffer.add_char b '\b'
         | 'f' -> Buffer.add_char b '\012'
         | 'n' -> Buffer.add_char b '\n'
         | 'r' -> Buffer.add_char b '\r'
         | 't' -> Buffer.add_char b '\t'
         | 'u' -> letter b (hex ())
         | _ -> raise Wrong);
        go ()
      | c -> Buffer.add_char b c; go ()
    in
    ignore (expect "\"" ());
    go ()
  in
  let number () =
    let from = !at in
    while !at < n && match text.[!at] with '0' .. '9' | '.' | 'e' | 'E' | '+' | '-' -> true | _ -> false do incr at done;
    let number = String.sub text from (!at - from) in
    if float_of_string_opt number = None then raise Wrong else Number number
  in
  (* [item]s with commas between them, up to [closing] *)
  let several closing item =
    let rec more items =
      let items = item () :: items in
      blank ();
      match next () with ',' -> more items | c when c = closing -> List.rev items | _ -> raise Wrong
    in
    incr at;
    blank ();
    if peek () = closing then begin incr at; [] end else more []
  in
  let rec value () =
    blank ();
    match peek () with
    | '"' -> String (string ())
    | '[' -> List (several ']' value)
    | '{' -> Object (several '}' member)
    | 't' -> expect "true" (Bool true)
    | 'f' -> expect "false" (Bool false)
    | 'n' -> expect "null" Null
    | '-' | '0' .. '9' -> number ()
    | _ -> raise Wrong
  and member () =
    blank ();
    let name = string () in
    blank ();
    ignore (expect ":" ());
    (name, value ())
  in
  let it = value () in
  blank ();
  if !at < n then raise Wrong else it

let%fixture wrong text = match parse text with _ -> false | exception Wrong -> true

let%test "all that there is" =
  parse {| { "a" : [ 1, -2.5e3, true, false, null, "x", [], {} ], "b":"" } |}
  = Object [ ("a", List [ Number "1"; Number "-2.5e3"; Bool true; Bool false; Null; String "x"; List []; Object [] ]); ("b", String "") ]

let%test "letters that are written with a backslash" =
  parse ("\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\\u00e9\\u20AC\\ud83d\\ude00\"") = String "\"\\/\b\012\n\r\tA\xc3\xa9\xe2\x82\xac\xf0\x9f\x98\x80"

let%test "half of a letter is none, and takes nothing with it" =
  parse "\"\\ud83d!\\ude00\\ud83d\\u0041\"" = String "\xef\xbf\xbd!\xef\xbf\xbd\xef\xbf\xbdA"

let%test_unit "what is none" =
  List.iter
    (fun text -> Hunt_unit.check text (wrong text))
    [ ""; " "; "{"; "["; "[1"; "[1,"; "[1,]"; "{\"a\"}"; "{\"a\":}"; "{a:1}"; "\""; "\"\\"; "\"\\x\""; "\"\\u12"; "\"\\u12g4\""; "tru"; "nul"; "-"; "1-2"; "1 2"; "{} x"; "<html>" ]

let member name = function Object members -> List.assoc_opt name members | _ -> None
let string = function String text -> Some text | _ -> None
let%prop "whatever comes, it says so or reads it" = fun (text : string) -> match parse text with _ -> true | exception Wrong -> true
let%prop "a text comes back as it was written" = fun (text : string) -> parse ("\"" ^ Http.escape_json text ^ "\"") = String (Http.utf_8 text)

let list = function List items -> items | _ -> []
let%test "asked for what is not there" = member "a" (List []) = None && string Null = None && list Null = []
