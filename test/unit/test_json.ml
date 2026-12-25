(* What an authority says. *)
open Json

let wrong_ text = match parse text with _ -> false | exception Wrong -> true

let%test "all that there is" =
  parse {| { "a" : [ 1, -2.5e3, true, false, null, "x", [], {} ], "b":"" } |}
  = Object [ ("a", List [ Number "1"; Number "-2.5e3"; Bool true; Bool false; Null; String "x"; List []; Object [] ]); ("b", String "") ]

let%test "letters that are written with a backslash" =
  parse ("\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\\u00e9\\u20AC\\ud83d\\ude00\"") = String "\"\\/\b\012\n\r\tA\xc3\xa9\xe2\x82\xac\xf0\x9f\x98\x80"

let%test "half of a letter is none, and takes nothing with it" =
  parse "\"\\ud83d!\\ude00\\ud83d\\u0041\"" = String "\xef\xbf\xbd!\xef\xbf\xbd\xef\xbf\xbdA"

let%test_unit "what is none" =
  List.iter
    (fun text -> Hunt_unit.check text (wrong_ text))
    [ ""; " "; "{"; "["; "[1"; "[1,"; "[1,]"; "{\"a\"}"; "{\"a\":}"; "{a:1}"; "\""; "\"\\"; "\"\\x\""; "\"\\u12"; "\"\\u12g4\""; "tru"; "nul"; "-"; "1-2"; "1 2"; "{} x"; "<html>" ]

let%prop "whatever comes, it says so or reads it" = fun (text : string) -> match parse text with _ -> true | exception Wrong -> true
let%prop "a text comes back as it was written" = fun (text : string) -> parse ("\"" ^ Http.escape_json text ^ "\"") = String (Http.utf_8 text)
let%test "asked for what is not there" = member "a" (List []) = None && string Null = None && list Null = []
