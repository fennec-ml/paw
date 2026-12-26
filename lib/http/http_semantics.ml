(* The airtight HTTP bits, kept PURE (Stdlib only) so every rule is unit-testable
   without a socket: content-encoding negotiation (Accept-Encoding + q-values),
   conditional requests (ETag / If-None-Match, Last-Modified / If-Modified-Since),
   and Range parsing (RFC 7233). The server layer wires these to actual IO. *)

(* small header helpers *)

(* case-insensitive header lookup (allocation-free; see {!Headers}) *)
let header (headers : (string * string) list) (name : string) : string option =
  Headers.get headers name

let trim = String.trim
let lower = String.lowercase_ascii

let split_commas (s : string) : string list =
  String.split_on_char ',' s |> List.map trim |> List.filter (fun x -> x <> "")

(* content-encoding negotiation *)

type encoding = Identity | Gzip | Deflate | Brotli

let encoding_token = function Identity -> "identity" | Gzip -> "gzip" | Deflate -> "deflate" | Brotli -> "br"

(* Parse one "token;q=0.5" element into (token, q). Missing q defaults to 1.0;
   a malformed q is treated as 1.0. q is clamped to [0,1]. *)
let parse_coding (elt : string) : string * float =
  match String.split_on_char ';' elt with
  | [] -> ("", 1.0)
  | tok :: params ->
    let tok = lower (trim tok) in
    let q =
      List.fold_left
        (fun acc p ->
          match String.split_on_char '=' p with
          | [ k; v ] when lower (trim k) = "q" -> (
            match float_of_string_opt (trim v) with Some f -> f | None -> acc)
          | _ -> acc)
        1.0 params
    in
    (tok, Float.max 0.0 (Float.min 1.0 q))

(* The one of [available] that the client likes best, and of equals the first. One that it does not name has the weight of "*", and
   without that it cannot read it. *)
let negotiate_encoding ?(accept = None) ?(available = [ Gzip; Deflate ]) () : encoding =
  match accept with
  | None | Some "" -> Identity
  | Some s ->
    let codings = List.map parse_coding (split_commas s) in
    let weight encoding =
      match List.assoc_opt (encoding_token encoding) codings with Some q -> q | None -> Option.value (List.assoc_opt "*" codings) ~default:0.
    in
    let better (best, most) encoding = let q = weight encoding in if q > most then (encoding, q) else (best, most) in
    fst (List.fold_left better (Identity, 0.) available)

let%test "absent -> identity"           = negotiate_encoding ~accept:None () = Identity
let%test "empty -> identity"            = negotiate_encoding ~accept:(Some "") () = Identity
let%test "gzip"                         = negotiate_encoding ~accept:(Some "gzip") () = Gzip
let%test "gzip,deflate -> gzip"         = negotiate_encoding ~accept:(Some "gzip, deflate") () = Gzip
let%test "deflate only"                 = negotiate_encoding ~accept:(Some "deflate") () = Deflate
let%test "gzip;q=0 forbids"             = negotiate_encoding ~accept:(Some "gzip;q=0, deflate") () = Deflate
let%test "br unsupported -> identity"   = negotiate_encoding ~accept:(Some "br") () = Identity
let%test "ties prefer gzip"             = negotiate_encoding ~accept:(Some "deflate;q=1.0, gzip;q=1.0") () = Gzip
let%test "higher-q deflate wins"        = negotiate_encoding ~accept:(Some "gzip;q=0.5, deflate;q=0.9") () = Deflate
let%test "* enables gzip"               = negotiate_encoding ~accept:(Some "*") () = Gzip
let%test "gzip;q=0,* -> deflate"        = negotiate_encoding ~accept:(Some "gzip;q=0, *") () = Deflate
let%test "garbage q -> treated 1.0"     = negotiate_encoding ~accept:(Some "gzip;q=banana") () = Gzip
let%test "q clamped >1"                 = negotiate_encoding ~accept:(Some "gzip;q=5") () = Gzip
let%test "negative q clamped to 0"      = negotiate_encoding ~accept:(Some "gzip;q=-1, deflate") () = Deflate
let%test "whitespace tolerant"          = negotiate_encoding ~accept:(Some "  gzip ;  q=0.8 ") () = Gzip
let%test "uppercase GZIP"              = negotiate_encoding ~accept:(Some "GZIP") () = Gzip
let%test "all forbidden -> identity"    = negotiate_encoding ~accept:(Some "gzip;q=0, deflate;q=0") () = Identity
let%test "identity;q=0 alone"           = negotiate_encoding ~accept:(Some "identity;q=0") () = Identity
let%test "empty elements ignored"       = negotiate_encoding ~accept:(Some ",,gzip,,") () = Gzip
let%test "br where there is some"       = negotiate_encoding ~accept:(Some "gzip, deflate, br") ~available:[ Brotli; Gzip ] () = Brotli
let%test "the client likes gzip better" = negotiate_encoding ~accept:(Some "gzip, br;q=0.5") ~available:[ Brotli; Gzip ] () = Gzip

(* ETag / conditional requests *)

(* A strong ETag is fine for our static content (we hash the bytes). Quote it. *)
let make_etag (content_hash_hex : string) : string = Printf.sprintf "\"%s\"" content_hash_hex
let%test "etag quoted"                  = make_etag "abc123" = "\"abc123\""

(* If-None-Match: a comma list of ETags or "*". Match is by entity-tag equality
   (we treat W/ weak prefixes as matching their strong form for GET/HEAD, which
   is what RFC 7232 allows for cache validation). *)

let if_none_match_satisfied ~etag (headers : (string * string) list) : bool =
  match header headers "if-none-match" with
  | None -> false
  | Some v ->
    let v = trim v in
    if v = "*" then true
    else
      let strip t =
        let t = trim t in
        let t = if String.length t >= 2 && String.sub t 0 2 = "W/" then String.sub t 2 (String.length t - 2) else t in
        trim t
      in
      List.exists (fun t -> strip t = strip etag) (split_commas v)

let%test "inm exact"                    = if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "\"abc123\"")]
let%test "inm star"                     = if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "*")]
let%test "inm weak matches strong"      = if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "W/\"abc123\"")]
let%test "inm in list"                  = if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "\"x\", \"abc123\", \"y\"")]
let%test "inm no match"                 = not (if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "\"other\"")])
let%test "inm absent"                   = not (if_none_match_satisfied ~etag:"\"abc123\"" [])
let%test "inm empty value"              = not (if_none_match_satisfied ~etag:"\"abc123\"" [("If-None-Match", "")])
let%test "inm ci header name"           = if_none_match_satisfied ~etag:"\"abc123\"" [("IF-NONE-MATCH", "\"abc123\"")]

(* If-Modified-Since: true (=> 304) when the resource's mtime is NOT newer than
   the date the client holds, which has whole seconds only. *)

let if_modified_since_satisfied ~mtime (headers : (string * string) list) : bool =
  match header headers "if-modified-since" with
  | None -> false
  | Some v -> (
    match Http_date.parse v with Some t -> Float.floor mtime <= t | None -> false)

let%test "ims not modified (older)" =
  let d = Http_date.format 1_000_000.0 in
  if_modified_since_satisfied ~mtime:999_000.0 [("If-Modified-Since", d)]

let%test "ims modified (newer)" =
  let d = Http_date.format 1_000_000.0 in
  not (if_modified_since_satisfied ~mtime:1_000_001.0 [("If-Modified-Since", d)])

let%test "ims equal -> not modified" =
  let d = Http_date.format 1_000_000.0 in
  if_modified_since_satisfied ~mtime:1_000_000.0 [("If-Modified-Since", d)]

let%test "ims garbage date"         = not (if_modified_since_satisfied ~mtime:0.0 [("If-Modified-Since", "xxx")])
let%test "ims absent"               = not (if_modified_since_satisfied ~mtime:0.0 [])

let%test "a date has whole seconds, a disk does not" =
  if_modified_since_satisfied ~mtime:1_000_000.75 [ ("If-Modified-Since", Http_date.format 1_000_000.) ]

(* Range (RFC 7233), single range only *)

type range = { first : int; last : int } (* inclusive, resolved against length *)

(* Parse "bytes=START-END" / "bytes=START-" / "bytes=-SUFFIX" against [len].
   Returns None for: non-bytes units, multiple ranges (we serve the whole body),
   or unsatisfiable ranges (caller should 416). Returns Some range otherwise. *)
let parse_range ~len (headers : (string * string) list) : [ `None | `Range of range | `Unsatisfiable ] =
  match header headers "range" with
  | None -> `None
  | Some v -> (
    let v = trim v in
    let prefix = "bytes=" in
    let plen = String.length prefix in
    if String.length v <= plen || lower (String.sub v 0 plen) <> prefix then `None
    else
      let spec = String.sub v (String.length prefix) (String.length v - String.length prefix) in
      (* multiple ranges (comma) -> we decline, serve full body *)
      if String.contains spec ',' then `None
      else
        match String.split_on_char '-' spec with
        | [ a; b ] -> (
          let a = trim a and b = trim b in
          match (a, b) with
          | "", "" -> `None
          | "", suffix -> (
            (* last N bytes *)
            match Headers.number suffix with
            | Some n when n > 0 && len > 0 ->
              let first = Stdlib.max 0 (len - n) in
              `Range { first; last = len - 1 }
            | Some _ -> `Unsatisfiable
            | None -> `None)
          | start, "" -> (
            match Headers.number start with
            | Some s when s < len -> `Range { first = s; last = len - 1 }
            | Some _ -> `Unsatisfiable
            | None -> `None)
          | start, stop -> (
            match (Headers.number start, Headers.number stop) with
            | Some s, Some e when s <= e && s < len ->
              `Range { first = s; last = Stdlib.min e (len - 1) }
            | Some s, Some e when s <= e -> `Unsatisfiable
            | _ -> `None))
        | _ -> `None)

let%test "range absent"                 = parse_range ~len:100 [] = `None
let%test "range 0-49"                   = parse_range ~len:100 [("Range","bytes=0-49")] = `Range { first = 0; last = 49 }
let%test "range open end 50-"           = parse_range ~len:100 [("Range","bytes=50-")] = `Range { first = 50; last = 99 }
let%test "range suffix -20"             = parse_range ~len:100 [("Range","bytes=-20")] = `Range { first = 80; last = 99 }
let%test "range clamp last"             = parse_range ~len:100 [("Range","bytes=90-200")] = `Range { first = 90; last = 99 }
let%test "range start past end"         = parse_range ~len:100 [("Range","bytes=100-200")] = `Unsatisfiable
let%test "range suffix 0 unsat"         = parse_range ~len:100 [("Range","bytes=-0")] = `Unsatisfiable
let%test "range multi declined"         = parse_range ~len:100 [("Range","bytes=0-1,5-6")] = `None
let%test "range non-bytes unit"         = parse_range ~len:100 [("Range","items=0-1")] = `None
let%test "range garbage"                = parse_range ~len:100 [("Range","bytes=abc")] = `None
let%test "range empty spec"             = parse_range ~len:100 [("Range","bytes=")] = `None
let%test "range just dash"              = parse_range ~len:100 [("Range","bytes=-")] = `None
let%test "range whole file"             = parse_range ~len:100 [("Range","bytes=0-99")] = `Range { first = 0; last = 99 }
let%test "range suffix > len"           = parse_range ~len:100 [("Range","bytes=-500")] = `Range { first = 0; last = 99 }
let%test "range missing bytes="         = parse_range ~len:100 [("Range","0-10")] = `None
let%test "range len 0 file"             = parse_range ~len:0 [("Range","bytes=0-0")] = `Unsatisfiable
let%test "only digits are a number"     = List.for_all (fun range -> parse_range ~len:100 [ ("Range", range) ] = `None) [ "bytes=0x1-5"; "bytes=1_0-20"; "bytes=-0x5"; "bytes=+1-5" ]

(* both together, for something that has a length *)

let is_weak etag = String.starts_with ~prefix:"W/" etag
let weak etag = if is_weak etag then etag else "W/" ^ etag

let not_modified ~etag ~mtime headers =
  if Headers.mem headers "if-none-match" then Option.fold etag ~none:false ~some:(fun etag -> if_none_match_satisfied ~etag headers)
  else Option.fold mtime ~none:false ~some:(fun mtime -> if_modified_since_satisfied ~mtime headers)

let%test "an ETag that does not match is not overruled by a date" =
  not (not_modified ~etag:(Some {|"a"|}) ~mtime:(Some 0.) [ ("If-None-Match", {|"b"|}); ("If-Modified-Since", Http_date.format 1_000_000.) ])

(* Whoever goes on with something wants the rest of the same, or else all of it (RFC 9110 §13.1.5). *)
let is_still_the_same ~etag ~mtime headers =
  match Headers.get headers "if-range" with
  | None -> true
  | Some said when String.length said > 0 && (said.[0] = '"' || is_weak said) -> Some said = etag && not (is_weak said)
  | Some said -> ( match (Http_date.parse said, mtime) with Some t, Some mtime -> Float.floor mtime = t | _ -> false)

let portion ~etag ~mtime ~length headers =
  if not_modified ~etag ~mtime headers then `Not_modified
  else if not (Headers.mem headers "range" && is_still_the_same ~etag ~mtime headers) then `Whole
  else match parse_range ~len:length headers with `None -> `Whole | `Range range -> `Part range | `Unsatisfiable -> `Unsatisfiable

let%test_unit "a part is for who has the beginning of the same" =
  let ask said = portion ~etag:(Some {|"a"|}) ~mtime:(Some 1_000_000.5) ~length:100 (("Range", "bytes=50-") :: List.map (fun said -> ("If-Range", said)) said) in
  let part = `Part { first = 50; last = 99 } in
  Hunt_unit.check "whoever says nothing" (ask [] = part);
  Hunt_unit.check "the same" (ask [ {|"a"|} ] = part && ask [ Http_date.format 1_000_000. ] = part);
  Hunt_unit.check "another" (List.for_all (fun said -> ask [ said ] = `Whole) [ {|"b"|}; {|W/"a"|}; Http_date.format 999_000.; "nonsense"; "" ])
