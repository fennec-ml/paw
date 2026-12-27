(* A path with holes. *)

type step = Name of string | One of string | Rest of string
type t = step list

(* Whether a name is a hole is seen in the pattern as it was written: %3A is a colon that only stands there. *)
let of_string pattern =
  let called name = String.sub name 1 (String.length name - 1) in
  let rec steps = function
    | [] -> []
    | [ "*" ] -> [ Rest "*" ]
    | [ name ] when name.[0] = '*' -> [ Rest (called name) ]
    | name :: after when name.[0] = ':' -> One (called name) :: steps after
    | name :: after -> List.map (fun name -> Name name) (Path.split (Path.plain ("/" ^ name))) @ steps after
  in
  steps (Path.split pattern)

let steps pattern = pattern

let path pattern =
  let names = List.filter_map (function Name name -> Some name | One _ | Rest _ -> None) pattern in
  if List.compare_lengths names pattern = 0 then Some ("/" ^ String.concat "/" names) else None

let meant name = if String.contains name '%' then Path.utf_8 (Path.decode name) else name

let taken ~rest pattern names =
  let rec go values pattern names =
    match (pattern, names) with
    | [], [] -> Some (List.rev values)
    | [ Rest called ], names -> Some (List.rev ((called, String.concat "/" (List.map rest names)) :: values))
    | One called :: pattern, name :: names -> go ((called, meant name) :: values) pattern names
    | Name this :: pattern, name :: names when String.equal this name -> go values pattern names
    | _ -> None
  in
  go [] pattern names

let read = taken ~rest:(fun name -> if String.contains name '%' then String.concat "%2F" (String.split_on_char '/' (meant name)) else name)

let fill pattern values =
  let value called =
    match List.assoc_opt called values with
    | Some value -> value
    | None -> invalid_arg (Printf.sprintf "a link needs a value for %S" called)
  in
  Path.of_names
    (List.concat_map (function Name name -> [ Path.decode name ] | One called -> [ value called ] | Rest called -> String.split_on_char '/' (value called)) pattern)

let spread pattern path = Option.map (fill pattern) (taken ~rest:meant pattern (Path.split path))

let%fixture shown = function None -> "none" | Some values -> String.concat ", " (List.map (fun (called, value) -> Printf.sprintf "%s=%S" called value) values)

let%test_unit "a name reaches whoever reads it as it is meant, also with a slash in it" =
  let reads pattern path expected = Hunt_unit.check_eq (pattern ^ " of " ^ path) ~show:shown ~expected ~got:(read (of_string pattern) (Path.split (Path.plain path))) in
  reads "/users/:id" "/users/42" (Some [ ("id", "42") ]);
  reads "/users/:id" "/users" None;
  reads "/users/:id" "/users/42/x" None;
  reads "/p/:pack/b/:board" "/p/a%20b/b/%C3%A9" (Some [ ("pack", "a b"); ("board", "\195\169") ]);
  reads "/tags/:tag" "/tags/AC%2FDC" (Some [ ("tag", "AC/DC") ]);
  reads "/tags/:tag" "/tags/%2e%2E%2fetc" (Some [ ("tag", "../etc") ]);
  reads "/tags/:tag" "/tags/%ff" (Some [ ("tag", "\239\191\189") ]);
  reads "/tags/:tag" "/tags/100%25" (Some [ ("tag", "100%") ]);
  reads "/tags/:tag" "/tags/%2561" (Some [ ("tag", "%61") ]);
  reads "/tags/gr\195\188n" "/tags/gr%c3%bcn" (Some []);
  reads "/files/*rest" "/files" (Some [ ("rest", "") ]);
  reads "/files/*rest" "/files/a%20b/c.txt" (Some [ ("rest", "a b/c.txt") ]);
  reads "/files/*rest" "/files/private%2Fx/100%25" (Some [ ("rest", "private%2Fx/100%") ]);
  reads "/*" "/a/b" (Some [ ("*", "a/b") ]);
  reads "/%3Aid" "/7" None;
  reads "/%3Aid" "/:id" (Some []);
  reads "/%2A" "/a" None

let%test_unit "a link that is made of names leads back to them" =
  let fills pattern values expected = Hunt_unit.check_eq pattern ~show:Fun.id ~expected ~got:(fill (of_string pattern) values) in
  fills "/tags/:tag" [ ("tag", "AC/DC") ] "/tags/AC%2FDC";
  fills "/tags/:tag/x" [ ("tag", "50% off?") ] "/tags/50%25%20off%3F/x";
  fills "/tags/:tag" [ ("tag", "") ] "/tags";
  fills "/files/*rest" [ ("rest", "a b/c") ] "/files/a%20b/c";
  fills "/" [] "/";
  Hunt_unit.check "a hole without a value"
    (match fill (of_string "/tags/:tag") [] with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why {|"tag"|})

let%prop "whatever the names are, the link that is made of them is read as them, and its path has them" [@count 2000] =
  let open Hunt_prop in
  let sign = Gen.oneof_list [ "a"; "/"; "%"; "."; ":"; "*"; "?"; "#"; " "; "2F"; "\195\188"; "\\"; "+"; ";" ] in
  let name = Gen.(map (fun name -> if Path.is_name name then name else "a") (map (String.concat "") (list_size (int_range 1 5) sign))) in
  forall ~print:Print.(triple string string (list string)) Gen.(triple name name (list_size (int_range 0 3) name)) @@ fun (tag, page, rest) ->
  let pattern = of_string "/t/:tag/:page/*rest" and whole = List.filter Path.is_name (List.concat_map (String.split_on_char '/') rest) in
  let path = fill pattern [ ("tag", tag); ("page", page); ("rest", String.concat "/" rest) ] in
  Path.plain path = path
  && read pattern (Path.split path) = Some [ ("tag", tag); ("page", page); ("rest", String.concat "/" whole) ]
  && Path.names path = "t" :: tag :: page :: whole
