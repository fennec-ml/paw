(* Headers are a list, as there are few of them. Names are compared without making other ones of them. *)

type t = (string * string) list

let same_letter a b = a = b || Char.lowercase_ascii a = Char.lowercase_ascii b

(* not a closure, since each request asks dozens of times *)
let rec same_from a b i n = i = n || (same_letter (String.unsafe_get a i) (String.unsafe_get b i) && same_from a b (i + 1) n)
let ci_equal a b = let n = String.length a in n = String.length b && same_from a b 0 n

let rec get headers name = match headers with [] -> None | (its, value) :: others -> if ci_equal its name then Some value else get others name
let get_all headers name = List.filter_map (fun (its, value) -> if ci_equal its name then Some value else None) headers
let rec mem headers name = match headers with [] -> false | (its, _) :: others -> ci_equal its name || mem others name
let delete headers name = List.filter (fun (its, _) -> not (ci_equal its name)) headers
let put headers name value = (name, value) :: (if mem headers name then delete headers name else headers)
let add headers name value = headers @ [ (name, value) ]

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
