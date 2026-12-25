(* Which hosts something is for. *)

type t = Exact of string | Suffix of string | Any

let without_dot s = if String.length s > 1 && String.ends_with ~suffix:"." s then String.sub s 0 (String.length s - 1) else s

let normalize host =
  (* an address of IPv6 has colons of its own, and stands in brackets for that *)
  let from = Option.value (String.rindex_opt host ']') ~default:0 in
  let name = match String.index_from_opt host from ':' with Some i -> String.sub host 0 i | None -> host in
  String.lowercase_ascii (without_dot (String.trim name))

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

let to_string = function Exact host -> host | Suffix suffix -> "*" ^ suffix | Any -> "*"

let matches pattern ~host =
  match pattern with
  | Any -> true
  | Exact name -> normalize host = name
  | Suffix suffix ->
    let host = normalize host in
    String.length host > String.length suffix && String.ends_with ~suffix host
