(* One call, one connection. The client of hunt is for tests only; this one is for servers, over {!Dial}. *)

type response = { status : int; headers : (string * string) list; body : string }

let is name (k, _) = String.lowercase_ascii k = String.lowercase_ascii name
let header_get headers name = Option.map snd (List.find_opt (is name) headers)
let wrong fmt = Printf.ksprintf failwith fmt

let split_at chars text =
  let n = String.length text in
  let rec from i = if i < n && not (String.contains chars text.[i]) then from (i + 1) else i in
  let i = from 0 in
  (String.sub text 0 i, String.sub text i (n - i))

(* ──── where a URL leads to ──── *)

type place = { secure : bool; host : string; port : int; authority : string; target : string }

(* What stands behind the host may be a secret, and so may the user before it: no sentence has them. *)
let place url =
  if String.exists (fun c -> c < ' ' || c = '\x7f') url then wrong "a URL to call has no line break in it, and no other control character";
  let scheme, rest = split_at ":" url in
  let secure =
    match String.lowercase_ascii scheme with
    | "https" when String.starts_with ~prefix:"://" rest -> true
    | "http" when String.starts_with ~prefix:"://" rest -> false
    | _ -> wrong "a URL to call begins with https:// or http://, and this one with %S" (fst (split_at ":/?#@" url))
  in
  let server, behind = split_at "/?#" (String.sub rest 3 (String.length rest - 3)) in
  if String.contains server '@' then wrong "a URL to call has no user in it: that belongs into the header Authorization";
  let usual = if secure then 443 else 80 in
  let host, port = Dial.place server ~usual in
  let target = fst (split_at "#" behind) in
  let encoded c = if c = ' ' || c > '~' then Printf.sprintf "%%%02X" (Char.code c) else String.make 1 c in
  { secure;
    host;
    port;
    authority = (if String.contains host ':' then "[" ^ host ^ "]" else host) ^ if port = usual then "" else Printf.sprintf ":%d" port;
    target = (if String.starts_with ~prefix:"/" target then "" else "/") ^ String.concat "" (List.map encoded (List.of_seq (String.to_seq target))) }

(* ──── what is asked ──── *)

(* What belongs to the connection is said here and nowhere else. *)
let ours header = List.exists (fun name -> is name header) [ "Connection"; "Content-Length"; "Transfer-Encoding" ]

let asked place ~meth ~headers ~body =
  let unless_given name value = if List.exists (is name) headers then [] else [ (name, value) ] in
  let headers =
    unless_given "Host" place.authority
    @ unless_given "User-Agent" "paw" (* Let's Encrypt answers nobody without one *)
    @ List.filter (fun header -> not (ours header)) headers
    @ [ ("Connection", "close") ]
    @ if body = "" && (meth = "GET" || meth = "HEAD") then [] else [ ("Content-Length", string_of_int (String.length body)) ]
  in
  let word text = text <> "" && String.for_all (fun c -> c > ' ' && c <= '~' && c <> ':') text in
  if not (word meth) then wrong "%S is no method" meth;
  let line (name, value) =
    if not (word name) then wrong "%S is no name of a header" name;
    if String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') value then wrong "the header %s has a line break in it" name;
    Printf.sprintf "%s: %s\r\n" name value
  in
  String.concat "" ((Printf.sprintf "%s %s HTTP/1.1\r\n" meth place.target :: List.map line headers) @ [ "\r\n"; body ])

(* ──── what is answered ──── *)

let most_head = 64 * 1024

let answer server ~meth ~at_most =
  let fail fmt = Dial.fail server fmt in
  let input = Eio.Buf_read.of_flow ~max_size:most_head (Dial.flow server) in
  let line () = try Eio.Buf_read.line input with Eio.Buf_read.Buffer_limit_exceeded -> fail "sends a line of more than %d KB" (most_head / 1024) in
  let head_line () =
    let line = try line () with End_of_file -> fail "has ended the connection without an answer" in
    if Eio.Buf_read.consumed_bytes input > most_head then fail "sends more than %d KB of headers" (most_head / 1024);
    line
  in
  let rec head () =
    let first = head_line () in
    let status =
      match Scanf.sscanf_opt first "HTTP/1.%_d %3d" Fun.id with
      | Some status when status >= 100 -> status
      | _ -> fail "speaks no HTTP here: it begins with %S" (String.sub first 0 (min 40 (String.length first)))
    in
    let rec fields before =
      match split_at ":" (head_line ()) with
      | "", "" -> List.rev before
      | _, "" -> fields before
      | name, value -> fields ((String.trim name, String.trim (String.sub value 1 (String.length value - 1))) :: before)
    in
    let headers = fields [] in
    (* an answer on the way: the server has seen the call, or has a hint for the browser *)
    if status < 200 && status <> 101 then head () else (status, headers)
  in
  let status, headers = head () in
  let body = Buffer.create 1024 in
  let has_room many = if many > at_most - Buffer.length body then fail "has an answer of more than %d bytes, which is all that is taken here" at_most in
  let rec take many =
    if many > 0 then begin
      Eio.Buf_read.ensure input 1;
      let next = Eio.Buf_read.peek input in
      let some = min many (Cstruct.length next) in
      has_room some;
      Buffer.add_string body (Cstruct.to_string next ~len:some);
      Eio.Buf_read.consume input some;
      take (many - some)
    end
  in
  let rec chunks () =
    let size = String.trim (fst (split_at ";" (line ()))) in
    match int_of_string_opt ("0x" ^ size) with
    | Some 0 -> ()
    | Some many when many > 0 ->
      has_room many;
      take many;
      if line () <> "" then fail "sends a chunk that is longer than it says";
      chunks ()
    | _ -> fail "sends a chunk without a length: %S" size
  in
  let cut_off all = fail "has cut off its answer, after %d%s bytes" (Buffer.length body) all in
  let every name = List.concat_map (fun (_, value) -> List.map String.trim (String.split_on_char ',' value)) (List.filter (is name) headers) in
  (match (List.map String.lowercase_ascii (every "Transfer-Encoding"), List.sort_uniq compare (every "Content-Length")) with
  | _ when meth = "HEAD" || status < 200 || status = 204 || status = 304 -> ()
  | [ "chunked" ], _ -> ( try chunks () with End_of_file -> cut_off "")
  | _ :: _ as codings, _ -> fail "sends its answer as %s, which is not understood here" (String.concat ", " codings)
  | [], [] -> ( try take max_int with End_of_file -> ())
  | [], lengths -> (
    match List.map int_of_string_opt lengths with
    | [ Some many ] when many >= 0 -> has_room many; ( try take many with End_of_file -> cut_off (Printf.sprintf " of %d" many))
    | _ -> fail "sends an answer without a length: %S" (String.concat ", " lengths)));
  { status; headers; body = Buffer.contents body }

let request ~net ?authenticator ?patience ?public ?(at_most = 8 * 1024 * 1024) ~meth ?(headers = []) ?(body = "") url =
  let place = place url in
  let asked = asked place ~meth ~headers ~body in
  Dial.connect ~net ?patience ?public ~host:place.host ~port:place.port @@ fun server ->
  let server = if place.secure then Dial.secure ?authenticator server else server in
  (* it may answer before it has taken all, and take no more *)
  Eio.Fiber.first
    (fun () -> (try Eio.Flow.copy_string asked (Dial.flow server) with Eio.Io _ -> ()); Eio.Fiber.await_cancel ())
    (fun () -> answer server ~meth ~at_most)
