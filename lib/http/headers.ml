(* Case-insensitive header operations over a plain assoc list. HTTP field names are
   case-insensitive (RFC 9110 §5.1); we keep the simple [(name, value) list]
   representation (header counts are small, so a list is cache-friendly and beats a
   hashtable) but compare names without allocating a lowercased copy per lookup. *)

type t = (string * string) list

(* allocation-free case-insensitive equality *)
let ci_equal (a : string) (b : string) : bool =
  let n = String.length a in
  n = String.length b
  &&
  let rec go i =
    i = n
    || (Char.lowercase_ascii (String.unsafe_get a i) = Char.lowercase_ascii (String.unsafe_get b i)
       && go (i + 1))
  in
  go 0

(* the first value bound to [name] (the common case) *)
let get (h : t) (name : string) : string option =
  let rec go = function
    | [] -> None
    | (k, v) :: rest -> if ci_equal k name then Some v else go rest
  in
  go h

(* every value bound to [name], in order — for repeatable fields (Set-Cookie, etc.) *)
let get_all (h : t) (name : string) : string list =
  List.filter_map (fun (k, v) -> if ci_equal k name then Some v else None) h

let rec mem (h : t) (name : string) : bool = match h with [] -> false | (k, _) :: rest -> ci_equal k name || mem rest name

(* remove every binding for [name] *)
let delete (h : t) (name : string) : t = List.filter (fun (k, _) -> not (ci_equal k name)) h

(* set [name] to a single [value], replacing any existing binding(s) *)
let put (h : t) (name : string) (value : string) : t = (name, value) :: (if mem h name then delete h name else h)

(* append a binding, keeping any existing one (for repeatable fields) *)
let add (h : t) (name : string) (value : string) : t = h @ [ (name, value) ]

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
