(* The headers of a request as HTTP/2 has them (RFC 9113 §8). *)

exception Malformed

(* no letter that could end a header or a line for somebody who passes this on with HTTP/1 *)
let is_value text = not (String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') text)

let is_name text =
  text <> ""
  && String.for_all (function 'a' .. 'z' | '0' .. '9' | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true | _ -> false) text

(* what is about a connection of HTTP/1 *)
let is_of_the_connection = function "connection" | "keep-alive" | "proxy-connection" | "transfer-encoding" | "upgrade" -> true | _ -> false

let check (name, value) =
  if not (is_name name && is_value value) || is_of_the_connection name || (name = "te" && value <> "trailers") then raise Malformed

(* HTTP/1 has no way to say these at all: they end the target there *)
let is_target text = String.for_all (fun c -> c > ' ' && c <> '\127') text

type said = { mutable meth : string; mutable scheme : string; mutable authority : string; mutable path : string }

let to_request ~scheme ~remote_ip headers =
  let said = { meth = ""; scheme = ""; authority = ""; path = "" } in
  let once before value = if before <> "" || value = "" || not (is_value value) then raise Malformed; value in
  let rec pseudo = function
    | (":method", value) :: rest -> said.meth <- once said.meth value; pseudo rest
    | (":scheme", value) :: rest -> said.scheme <- once said.scheme value; pseudo rest
    | (":path", value) :: rest -> said.path <- once said.path value; pseudo rest
    | (":authority", value) :: rest -> said.authority <- once said.authority value; pseudo rest
    | rest -> rest
  in
  let headers = pseudo headers in
  List.iter check headers;
  if said.meth = "" || said.scheme = "" || said.path = "" || not (is_name (String.lowercase_ascii said.meth)) then raise Malformed;
  if not (is_target said.path && is_target said.authority) then raise Malformed;
  if said.path.[0] <> '/' && not (said.path = "*" && said.meth = "OPTIONS") then raise Malformed;
  let host =
    match (said.authority, Headers.get_all headers "host") with
    | "", [ host ] when host <> "" -> host
    | "", _ -> raise Malformed
    | authority, ([] | [ _ ]) -> authority
    | _ -> raise Malformed
  in
  (* a browser sends each cookie by itself, so that those that stay the same are in the table *)
  let headers =
    match Headers.get_all headers "cookie" with [] | [ _ ] -> headers | several -> Headers.put headers "cookie" (String.concat "; " several)
  in
  let headers = Headers.put headers "host" host in
  let path, query_string = match String.index_opt said.path '?' with None -> (said.path, "") | Some i -> (String.sub said.path 0 i, String.sub said.path (i + 1) (String.length said.path - i - 1)) in
  Http.make_request ~meth:(Http.meth_of_string said.meth) ~path ~query_string ~headers ~host:(Host_pattern.normalize host) ~scheme ~remote_ip ~version:"HTTP/2.0" ()

(* So many bytes have to come. *)
let length (req : Http.request) =
  match Headers.get_all req.headers "content-length" with
  | [] -> None
  | [ value ] -> ( match Headers.number value with Some n -> Some n | None -> raise Malformed)
  | _ -> raise Malformed
