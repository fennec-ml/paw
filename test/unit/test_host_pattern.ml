(* Host_pattern. *)
open Host_pattern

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

let%test "exact > suffix"             = specificity (Result.get_ok (of_string "acme.com")) > specificity (Result.get_ok (of_string "*.acme.com"))
let%test "longer suffix > shorter"    = specificity (Result.get_ok (of_string "*.api.acme.com")) > specificity (Result.get_ok (of_string "*.acme.com"))
let%test "suffix > any"               = specificity (Result.get_ok (of_string "*.acme.com")) > specificity (Result.get_ok (of_string "*"))
let%test "exact > any"                = specificity (Result.get_ok (of_string "acme.com")) > specificity (Result.get_ok (of_string "*"))

(* normalization is a fixpoint: re-normalizing a host never changes it (and never raises on
   arbitrary input — host headers are attacker-controlled). *)
let%prop "normalize is idempotent" = fun (h : string) -> normalize (normalize h) = normalize h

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
