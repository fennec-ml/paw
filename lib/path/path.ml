(* See the interface. *)

let hex = function '0' .. '9' as c -> Char.code c - 48 | 'a' .. 'f' as c -> Char.code c - 87 | 'A' .. 'F' as c -> Char.code c - 55 | _ -> -1

let decode ?(plus = '+') s =
  if not (String.contains s '%' || (plus <> '+' && String.contains s '+')) then s
  else begin
    let n = String.length s in
    let b = Buffer.create n in
    let rec from i =
      if i < n then
        match s.[i] with
        | '%' when i + 2 < n && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0 ->
          Buffer.add_char b (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2]));
          from (i + 3)
        | '+' -> Buffer.add_char b plus; from (i + 1)
        | c -> Buffer.add_char b c; from (i + 1)
    in
    from 0;
    Buffer.contents b
  end

let escape b c = Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c))

let encode s =
  let b = Buffer.create (String.length s + 8) in
  String.iter (function ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~') as c -> Buffer.add_char b c | c -> escape b c) s;
  Buffer.contents b

(* WHATWG's decoding, which a browser does wherever it reads a text *)
let utf_8 s =
  if String.is_valid_utf_8 s then s
  else begin
    let b = Buffer.create (String.length s + 8) in
    let rec from i =
      if i < String.length s then begin
        let letter = String.get_utf_8_uchar s i in
        Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar letter);
        from (i + Uchar.utf_decode_length letter)
      end
    in
    from 0;
    Buffer.contents b
  end

(* what can stand in a path as it is: RFC 3986's pchar without its escapes *)
let stands = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' | ';' | '=' | ':' | '@' -> true
  | _ -> false

(* Nearly every path that comes in is plain, and each request asks: one look at each byte, and nothing is allocated. *)
let is_plain path =
  let n = String.length path in
  let is_name began until =
    match until - began with
    | 0 -> false
    | 1 -> path.[began] <> '.'
    | 2 -> not (path.[began] = '.' && path.[began + 1] = '.')
    | _ -> true
  in
  let rec from began i =
    if i = n then is_name began i
    else if path.[i] = '/' then is_name began i && from (i + 1) (i + 1)
    else stands path.[i] && from began (i + 1)
  in
  n > 0 && path.[0] = '/' && (n = 1 || from 1 1)

let written = function
  | [] -> "/"
  | names ->
    let b = Buffer.create 64 in
    List.iter (fun name -> Buffer.add_char b '/'; String.iter (fun c -> if stands c then Buffer.add_char b c else escape b c) name) names;
    Buffer.contents b

let plain path =
  if is_plain path then path
  else
    let step above name =
      match decode name with
      | "" | "." -> above
      | ".." -> ( match above with [] -> [] | _ :: rest -> rest)
      | name -> name :: above
    in
    written (List.rev (List.fold_left step [] (String.split_on_char '/' path)))

let split path = List.filter (fun name -> name <> "") (String.split_on_char '/' path)
let names path = List.map decode (split path)
let is_name = function "" | "." | ".." -> false | _ -> true
let of_names names = written (List.filter is_name names)

let address s =
  let stands = function '"' | '<' | '>' | '\\' | '^' | '`' | '{' | '|' | '}' -> false | '!' .. '~' -> true | _ -> false in
  if String.for_all stands s then s
  else begin
    let b = Buffer.create (String.length s + 16) in
    String.iter (fun c -> if stands c then Buffer.add_char b c else escape b c) s;
    Buffer.contents b
  end

let covers above path =
  let n = String.length above in
  n <= 1 || (String.starts_with ~prefix:above path && (String.length path = n || path.[n] = '/'))

let%test_unit "one form for all ways to write a path" =
  let is written it = Hunt_unit.check (Printf.sprintf "%S is %S" written it) (plain written = it) in
  List.iter (fun path -> is path path) [ "/"; "/a"; "/a/b.html"; "/..."; "/.well-known/x"; "/a..b/.c"; "/a;v=1,2/b@c:d"; "/it's/(a)/~b!$&*+=" ];
  is "" "/"; is "a" "/a"; is "*" "/*"; is "//" "/"; is "/." "/"; is "/a/.." "/"; is "/../.." "/"; is "/a/b/" "/a/b"; is "/a/%2E%2E/b" "/b"; is "/a/%2e./b" "/b";
  is "/gr\195\188n/a b" "/gr%C3%BCn/a%20b"; is "/gr%c3%bcn" "/gr%C3%BCn"; is "/%7Ea%27" "/~a'"; is "/a%2fb" "/a%2Fb"; is "/a%2F..%2Fb" "/a%2F..%2Fb"; is "/%252e%252e" "/%252e%252e";
  is "/100%" "/100%25"; is "/%zz%4" "/%25zz%254"; is "/a?b#c" "/a%3Fb%23c"; is "/a%00b" "/a%00b"; is "/a\\b" "/a%5Cb"; is "/a+b" "/a+b"; is "/%ff" "/%FF"

let%prop "a path in its one form stays what it is, without steps and empty names" [@count 5000] =
  let open Hunt_prop in
  let sign = Gen.oneof_list (List.of_seq (String.to_seq "//..%%2eEfF05aZ \000\195\188;:?")) in
  forall ~print:Print.string Gen.(map (fun signs -> String.of_seq (List.to_seq signs)) (list_size (int_range 0 11) sign)) @@ fun written ->
  let path = plain written in
  (if String.contains path '%' then plain path = path else plain path == path)
  && (path = "/" || match String.split_on_char '/' path with "" :: names -> List.for_all (fun name -> not (List.mem (decode name) [ ""; "."; ".." ])) names | _ -> false)

let%test "a base ends where a name does" = covers "/" "/a" && covers "/a" "/a" && covers "/a" "/a/b" && (not (covers "/a" "/ab")) && not (covers "/a/b" "/a")
let%test "what is escaped is read again" = List.for_all (fun s -> decode (encode s) = s) [ "a b"; "100%"; "a+b/c?d"; "gr\195\188n"; "\000\255" ]

let%test "an address keeps what it means" =
  address "/gr\195\188n/a b?q=\"x\"&r=%2F#c" = "/gr%C3%BCn/a%20b?q=%22x%22&r=%2F#c" && address "/\\evil\r\nx: y" = "/%5Cevil%0D%0Ax:%20y"
