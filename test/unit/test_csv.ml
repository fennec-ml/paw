(* Csv. *)
open Csv

let%test "plain cells, LF and CRLF line ends, no trailing empty row" =
  parse "a,b\n1,2\n" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\r\n1,2\r\n" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\r1,2" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\n1,2" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "" = Ok []

let%test "quoted cells: separators, doubled quotes and line breaks inside" =
  parse "name,note\n\"Den, Ridge\",\"said \"\"hi\"\"\"\n\"two\nlines\",x\n"
  = Ok [ [ "name"; "note" ]; [ "Den, Ridge"; "said \"hi\"" ]; [ "two\nlines"; "x" ] ]

let%test "empty cells and blank lines are kept where they are" =
  parse "a,,c\n\n,\n" = Ok [ [ "a"; ""; "c" ]; [ "" ]; [ ""; "" ] ]

let%test "Excel's byte-order mark is not part of the first header" =
  parse "\xEF\xBB\xBFname,region\nx,y\n" = Ok [ [ "name"; "region" ]; [ "x"; "y" ] ]

let%test "another separator: semicolons, tabs" =
  parse ~sep:';' "a;b\n1,5;2\n" = Ok [ [ "a"; "b" ]; [ "1,5"; "2" ] ] && parse ~sep:'\t' "a\tb\n" = Ok [ [ "a"; "b" ] ]

let%test "a quote that never closes is an error naming the line it opened on" =
  parse "a,b\n1,\"open\nstill\n" = Error { line = 2; msg = "a quoted cell never closes" }

let%test "records: by header name, line numbers survive multi-line cells, ragged rows pad and trim" =
  match records "name , email\n\"Ridge\nden\",r@x.io\nSandpit\nA,b,extra\n\n" with
  | Ok [ r1; r2; r3; r4 ] ->
    r1.line = 2 && get r1 "name" = "Ridge\nden" && get r1 "email" = "r@x.io"
    && r2.line = 4 && get r2 "name" = "Sandpit" && get r2 "email" = ""
    && r3.line = 5 && r3.cells = [ ("name", "A"); ("email", "b") ]
    && r4.line = 6 && is_blank r4 && not (is_blank r1)
    && get r1 "nope" = ""
  | _ -> false

let%test "records of an empty document: no header row" = records "" = Error { line = 1; msg = "no header row" }

let%test "writing quotes only what needs it, CRLF lines, optional BOM" =
  to_string [ [ "name"; "note" ]; [ "Den, Ridge"; "said \"hi\"" ]; [ "two\nlines"; " pad" ]; [ "plain"; "" ] ]
  = "name,note\r\n\"Den, Ridge\",\"said \"\"hi\"\"\"\r\n\"two\nlines\",\" pad\"\r\nplain,\r\n"
  && to_string ~bom:true [ [ "x" ] ] = "\xEF\xBB\xBFx\r\n"

let%test "neutralize defuses formulas but leaves numbers alone" =
  to_string ~neutralize:true [ [ "=HYPERLINK(\"x\")"; "+49 30 1234"; "-5"; "+3.5"; "@sum"; "-cmd|x"; "ok" ] ]
  = "\"'=HYPERLINK(\"\"x\"\")\",'+49 30 1234,-5,+3.5,'@sum,'-cmd|x,ok\r\n"

let%test "a guard is unambiguous: restore undoes neutralize, even on cells that look guarded already" =
  List.for_all
    (fun v -> restore (match parse ~neutralized:false (to_string ~neutralize:true [ [ v ] ]) with Ok [ [ c ] ] -> c | _ -> "?") = v)
    [ "=x"; "'=x"; "''=x"; "'tis"; "-5"; "+cmd"; "plain"; "'"; "" ]
  && parse ~neutralized:true (to_string ~neutralize:true [ [ "=1+1"; "'=2"; "ok" ] ]) = Ok [ [ "=1+1"; "'=2"; "ok" ] ]

let%prop "neutralize then restore is the identity on any cell" = fun (v : string) ->
  let g = if guarded v then "'" ^ v else v in
  restore g = v

let%prop "what to_string writes, parse reads back exactly" =
  let open Hunt_prop in
  let cell = Gen.(string_size ~gen:(oneof_list [ 'a'; 'Z'; ','; '"'; '\n'; '\r'; ' '; ';'; '1' ]) (int_range 0 6)) in
  forall
    ~print:Print.(list (list string))
    Gen.(list_size (int_range 1 6) (list_size (int_range 1 5) cell))
    (fun rows -> parse (to_string rows) = Ok rows)
