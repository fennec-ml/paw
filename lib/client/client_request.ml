(* What is asked of another server, and where. *)

let wrong fmt = Printf.ksprintf failwith fmt
let is name (k, _) = Headers.ci_equal k name

let split_at chars text =
  let n = String.length text in
  let rec from i = if i < n && not (String.contains chars text.[i]) then from (i + 1) else i in
  let i = from 0 in
  (String.sub text 0 i, String.sub text i (n - i))

type place = { secure : bool; host : string; port : int; authority : string; target : string }

(* What stands behind the host may be a secret, and so may the user before it: no sentence has them. *)
let place url =
  if String.exists (fun c -> c < ' ' || c = '\x7f') url then wrong "a URL to call has no line break in it, and no other control character";
  let scheme, rest = split_at ":" url in
  let secure =
    match String.lowercase_ascii scheme with
    | ("https" | "wss") when String.starts_with ~prefix:"://" rest -> true
    | ("http" | "ws") when String.starts_with ~prefix:"://" rest -> false
    | _ -> wrong "a URL to call begins with https:// or http://, and this one with %S" (fst (split_at ":/?#@" url))
  in
  let server, behind = split_at "/?#" (String.sub rest 3 (String.length rest - 3)) in
  if String.contains server '@' then wrong "a URL to call has no user in it: that belongs into the header Authorization";
  let usual = if secure then 443 else 80 in
  let host, port = Dial.place server ~usual in
  let target = fst (split_at "#" behind) in
  let encoded c = if c = ' ' || c > '~' then Printf.sprintf "%%%02X" (Char.code c) else String.make 1 c in
  { secure;
    host = String.lowercase_ascii host;
    port;
    authority = (if String.contains host ':' then "[" ^ host ^ "]" else host) ^ (if port = usual then "" else Printf.sprintf ":%d" port);
    target = (if String.starts_with ~prefix:"/" target then "" else "/") ^ String.concat "" (List.map encoded (List.of_seq (String.to_seq target))) }

(* Where a [Location] leads that stands in the answer of this place (RFC 3986 §5.2). *)
let follow from location =
  let origin = (if from.secure then "https://" else "http://") ^ from.authority in
  let path, _ = split_at "?" from.target in
  let folder = String.sub path 0 (String.rindex path '/' + 1) in
  let without_steps target =
    let path, query = split_at "?" target in
    let step up = function "." -> up | ".." -> (match up with _ :: rest -> rest | [] -> []) | name -> name :: up in
    let names = match String.split_on_char '/' path with "" :: names -> names | names -> names in
    let is_folder = match List.rev names with (("." | "..") :: _) -> true | _ -> false in
    "/" ^ String.concat "/" (List.rev (List.fold_left step [] names)) ^ (if is_folder && List.fold_left step [] names <> [] then "/" else "") ^ query
  in
  let location = String.trim location in
  let to_place = fst (split_at "#" location) in
  match fst (split_at ":/?" to_place), to_place with
  | _, "" -> origin ^ from.target
  | scheme, _ when String.length scheme < String.length to_place && to_place.[String.length scheme] = ':' -> to_place
  | _ when String.starts_with ~prefix:"//" to_place -> (if from.secure then "https:" else "http:") ^ to_place
  | _ when to_place.[0] = '/' -> origin ^ without_steps to_place
  | _ when to_place.[0] = '?' -> origin ^ path ^ to_place
  | _ -> origin ^ without_steps (folder ^ to_place)

type body =
  | Text of string
  | Source of { length : int option; source : Body.source }

(* What belongs to the connection is said here and nowhere else. *)
let ours header = List.exists (fun name -> is name header) [ "Connection"; "Content-Length"; "Transfer-Encoding" ]

let head place ~meth ~headers ~connection ~body =
  let unless_given name value = if Headers.mem headers name then [] else [ (name, value) ] in
  let body_headers =
    match body with
    | Text "" when meth = "GET" || meth = "HEAD" || connection = "Upgrade" -> []
    | Text text -> [ ("Content-Length", string_of_int (String.length text)) ]
    | Source { length = Some length; _ } -> [ ("Content-Length", string_of_int length) ]
    | Source { length = None; _ } -> [ ("Transfer-Encoding", "chunked") ]
  in
  let headers =
    unless_given "Host" place.authority
    @ unless_given "User-Agent" "paw" (* Let's Encrypt answers nobody without one *)
    @ List.filter (fun header -> not (ours header)) headers
    @ (if connection = "" then [] else [ ("Connection", connection) ])
    @ body_headers
  in
  let word text = text <> "" && String.for_all (fun c -> c > ' ' && c <= '~' && c <> ':') text in
  if not (word meth) then wrong "%S is no method" meth;
  let line (name, value) =
    if not (word name) then wrong "%S is no name of a header" name;
    if String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') value then wrong "the header %s has a line break in it" name;
    Printf.sprintf "%s: %s\r\n" name value
  in
  String.concat "" ((Printf.sprintf "%s %s HTTP/1.1\r\n" meth place.target :: List.map line headers) @ [ "\r\n" ])

(* One that has less than it says cannot be told so any more: the server has to see that it breaks off. *)
let send_body flow = function
  | Text "" -> ()
  | Text text -> Eio.Flow.copy_string text flow
  | Source { length = Some length; source } ->
    let piece = Cstruct.create (max 1 (min length 65536)) in
    let rec go left =
      if left > 0 then
        match Eio.Flow.single_read source (Cstruct.sub piece 0 (min left (Cstruct.length piece))) with
        | n -> Eio.Flow.write flow [ Cstruct.sub piece 0 n ]; go (left - n)
        | exception End_of_file -> wrong "a body of %d bytes to send ended after %d" length (length - left)
    in
    go length
  | Source { length = None; source } ->
    let piece = Cstruct.create 65536 in
    let rec go () =
      match Eio.Flow.single_read source piece with
      | n ->
        Eio.Flow.write flow [ Cstruct.of_string (Printf.sprintf "%x\r\n" n); Cstruct.sub piece 0 n; Cstruct.of_string "\r\n" ];
        go ()
      | exception End_of_file -> Eio.Flow.copy_string "0\r\n\r\n" flow
    in
    go ()
