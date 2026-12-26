(* Headers are a list, as there are few of them. Names are compared without making other ones of them. *)

type t = (string * string) list

let same_letter a b = a = b || Char.lowercase_ascii a = Char.lowercase_ascii b

(* not a closure, since each request asks dozens of times *)
let rec same_from a b i n = i = n || (same_letter (String.unsafe_get a i) (String.unsafe_get b i) && same_from a b (i + 1) n)
let ci_equal a b = let n = String.length a in n = String.length b && same_from a b 0 n
let%test "ci_equal same case"  = ci_equal "Content-Type" "Content-Type"
let%test "ci_equal diff case"  = ci_equal "content-type" "Content-Type"
let%test "ci_equal diff len"   = not (ci_equal "host" "hosts")
let%test "ci_equal diff content" = not (ci_equal "X-A" "X-B")
let%test "ci_equal mixed case" = ci_equal "Content-Type" "content-TYPE"

let rec get headers name = match headers with [] -> None | (its, value) :: others -> if ci_equal its name then Some value else get others name
let%test "get ci"              = get [("Content-Type","text/html")] "content-type" = Some "text/html"
let%test "get first of multi"  = get [("X-A","1");("X-A","2")] "x-a" = Some "1"
let%test "get absent"          = get [("X-Foo","1")] "X-Bar" = None

let get_all headers name = List.filter_map (fun (its, value) -> if ci_equal its name then Some value else None) headers
let%test "get_all multi"       = get_all [("Set-Cookie","a"); ("set-cookie","b")] "Set-Cookie" = ["a";"b"]

let rec mem headers name = match headers with [] -> false | (its, _) :: others -> ci_equal its name || mem others name
let%test "mem ci"              = mem [("Host","x")] "host"
let%test "not mem"             = not (mem [("Host","x")] "other")

let delete headers name = List.filter (fun (its, _) -> not (ci_equal its name)) headers
let%test "delete removes all"  = delete [("X","1");("x","2");("Y","3")] "X" = [("Y","3")]

let put headers name value = (name, value) :: (if mem headers name then delete headers name else headers)
let%test "put replaces"        = put [("X","old")] "X" "new" = [("X","new")]

(* One property over a SMALL, realistic header list (a few short printable names/values), checking
   the get/put/delete/case laws together — subsumes the old hand-built shared-multi-list tests.
   NB: a naive type-driven [(string*string) list] generator is correct but its deeply-nested shrink
   trees cost ~5s/property — too slow for the fast unit gate — so the sizes are bounded here. *)

let%prop "get/put/delete obey their algebraic laws" =
  let open Hunt_prop in
  let s = Gen.(string_size ~gen:char_printable (int_range 0 8)) in
  forall
    ~print:(fun (h, k, v) -> Printf.sprintf "(%d entries, k=%S, v=%S)" (List.length h) k v)
    Gen.(triple (list_size (int_range 0 6) (pair s s)) s s)
    (fun (h, k, v) ->
      get (put h k v) k = Some v                     (* put then get the name → that value *)
      && get_all (put h k v) k = [ v ]               (* put leaves exactly one binding *)
      && get_all (delete h k) k = []                 (* delete removes every binding *)
      && get h k = get h (String.uppercase_ascii k)) (* name lookup is case-insensitive *)

let add headers name value = headers @ [ (name, value) ]
let%test "add appends"         = add [("X","1")] "X" "2" = [("X","1");("X","2")]
let%test "add keeps insertion order" = add [ ("X", "1") ] "X" "2" = [ ("X", "1"); ("X", "2") ]

(* [text] has [token] between its commas. Parameters behind a semicolon count as part of it. *)
let lists text token =
  let n = String.length text and m = String.length token in
  let blank i = text.[i] = ' ' || text.[i] = '\t' in
  let rec same i k = k = m || (Char.lowercase_ascii (String.unsafe_get text (i + k)) = String.unsafe_get token k && same i (k + 1)) in
  let rec ends i = i = n || text.[i] = ',' || (blank i && ends (i + 1)) in
  let rec next i = if i >= n then false else if text.[i] = ',' then from (i + 1) else next (i + 1)
  and from i = if i < n && blank i then from (i + 1) else (i + m <= n && same i 0 && ends (i + m)) || next i in
  from 0

let rec has_token h name token =
  match h with
  | [] -> false
  | (k, v) :: rest -> (ci_equal k name && lists v token) || has_token rest name token

(* digits and nothing else: OCaml would read "0x10" and "1_000", too *)
let number s = if s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s then int_of_string_opt s else None
