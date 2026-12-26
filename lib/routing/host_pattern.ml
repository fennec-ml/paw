(* Which hosts something is for. *)

type t = Exact of string | Suffix of string | Any

let without_dot s = if String.length s > 1 && String.ends_with ~suffix:"." s then String.sub s 0 (String.length s - 1) else s

let normalize host =
  (* an address of IPv6 has colons of its own, and stands in brackets for that *)
  let from = Option.value (String.rindex_opt host ']') ~default:0 in
  let name = match String.index_from_opt host from ':' with Some i -> String.sub host 0 i | None -> host in
  String.lowercase_ascii (without_dot (String.trim name))

(* normalization is a fixpoint: re-normalizing a host never changes it (and never raises on
   arbitrary input — host headers are attacker-controlled). *)

let%prop "normalize is idempotent" = fun (h : string) -> normalize (normalize h) = normalize h

let of_string text =
  let wrong why = Error (Printf.sprintf "invalid host pattern %S: %s" text why) in
  match String.lowercase_ascii (String.trim text) with
  | "" -> wrong "empty"
  | "*" -> Ok Any
  | pattern when String.contains pattern ' ' -> wrong "contains whitespace"
  | pattern when String.starts_with ~prefix:"*." pattern ->
    let suffix = without_dot (String.sub pattern 1 (String.length pattern - 1)) in
    if String.length suffix < 2 || suffix.[1] = '.' || String.contains suffix '*' then wrong {|'*.' needs a domain after it, e.g. "*.example.com"|} else Ok (Suffix suffix)
  | pattern when String.contains pattern '*' -> wrong {|'*' is only allowed alone ("*") or as a single leading label ("*.example.com")|}
  | pattern -> Ok (Exact (without_dot pattern))

let%test "exact"                      = of_string "acme.com" = Ok (Exact "acme.com")
let%test "exact lowercases"           = of_string "ACME.com" = Ok (Exact "acme.com")
let%test "exact strips trailing dot"  = of_string "acme.com." = Ok (Exact "acme.com")
let%test "suffix"                     = of_string "*.acme.com" = Ok (Suffix ".acme.com")
let%test "catch-all"                  = of_string "*" = Ok Any
let%test "empty → error"              = Result.is_error (of_string "")
let%test "whitespace-only → error"    = Result.is_error (of_string "   ")
let%test "internal space → error"     = Result.is_error (of_string "ac me.com")
let%test "'*.' alone → error"         = Result.is_error (of_string "*.")
let%test "mid '*' → error"            = Result.is_error (of_string "a*b")
let%test "'*foo' (not '*.') → error"  = Result.is_error (of_string "*foo")
let%test "double wildcard → error"    = Result.is_error (of_string "*.*.com")

let to_string = function Exact host -> host | Suffix suffix -> "*" ^ suffix | Any -> "*"
(* parsing a pattern and rendering it back round-trips exactly. Generates valid patterns from
   lowercase dotted labels (a suffix needs ≥2 labels so its remainder clears the 2-char floor). *)

let%prop "of_string then to_string round-trips a valid pattern" =
  let open Hunt_prop in
  let label = Gen.(string_size ~gen:(map (fun n -> Char.chr (Char.code 'a' + n)) (int_range 0 25)) (int_range 1 5)) in
  let dotted ~min = Gen.(map (String.concat ".") (list_size (int_range min 3) label)) in
  let pat = Gen.(oneof [ pure Any;
                         map (fun h -> Exact h) (dotted ~min:1);
                         map (fun h -> Suffix ("." ^ h)) (dotted ~min:2) ]) in
  forall ~print:to_string pat (fun p -> of_string (to_string p) = Ok p)

let matches pattern ~host =
  match pattern with
  | Any -> true
  | Exact name -> normalize host = name
  | Suffix suffix ->
    let host = normalize host in
    String.length host > String.length suffix && String.ends_with ~suffix host

let%test "exact matches"              = matches (Result.get_ok (of_string "acme.com")) ~host:"acme.com"
let%test "exact matches w/ :port"     = matches (Result.get_ok (of_string "acme.com")) ~host:"acme.com:8020"
let%test "exact case-insensitive"     = matches (Result.get_ok (of_string "acme.com")) ~host:"ACME.COM"
let%test "exact rejects other"        = not (matches (Result.get_ok (of_string "acme.com")) ~host:"other.com")
let%test "suffix matches subdomain"   = matches (Result.get_ok (of_string "*.acme.com")) ~host:"api.acme.com"
let%test "suffix matches deep"        = matches (Result.get_ok (of_string "*.acme.com")) ~host:"a.b.acme.com"
let%test "suffix needs ≥1 label"      = not (matches (Result.get_ok (of_string "*.acme.com")) ~host:"acme.com")
let%test "suffix rejects other base"  = not (matches (Result.get_ok (of_string "*.acme.com")) ~host:"api.other.com")
let%test "any matches anything"       = matches Any ~host:"whatever.com"
let%test "any matches empty host"     = matches Any ~host:""
let%test "exact rejects empty host"   = not (matches (Result.get_ok (of_string "acme.com")) ~host:"")
