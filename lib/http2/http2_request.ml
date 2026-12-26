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

let%fixture usual = [ (":method", "GET"); (":scheme", "https"); (":authority", "Example.com:443"); (":path", "/a%20b?c=d") ]
let%fixture made () = to_request ~scheme:"https" ~remote_ip:None

let%test "it is a request like others" =
  let req = (made ()) (usual @ [ ("cookie", "a=1"); ("accept", "*/*"); ("cookie", "b=2") ]) in
  req.meth = GET && req.path = "/a%20b" && req.query_string = "c=d" && req.host = "example.com" && req.version = "HTTP/2.0"
  && Headers.get_all req.headers "cookie" = [ "a=1; b=2" ]
  && Headers.get req.headers "host" = Some "Example.com:443"

let%test "a proxy may say the host as HTTP/1 does" = ((made ()) (List.remove_assoc ":authority" usual @ [ ("host", "example.com") ])).host = "example.com"

let%test_unit "what is not whole, or can be read in two ways, is none" =
  let none what headers = Hunt_unit.check_raises what (( = ) Malformed) (fun () -> ignore ((made ()) headers)) in
  List.iter (fun name -> none ("without " ^ name) (List.remove_assoc name usual)) [ ":method"; ":scheme"; ":authority"; ":path" ];
  List.iter (fun header -> none ("twice " ^ fst header) (header :: usual)) usual;
  let with_ what header = none what (usual @ [ header ]) in
  with_ "one of these behind the others" (":path", "/");
  with_ "one that is none" (":protocol", "websocket");
  with_ "large letters" ("Accept", "*/*");
  with_ "a space in a name" ("a b", "c");
  with_ "no name" ("", "c");
  with_ "a header in a header" ("a", "b\r\nx: y");
  with_ "a NUL" ("a", "b\000");
  with_ "what is about a connection" ("connection", "close");
  with_ "chunks" ("transfer-encoding", "chunked");
  with_ "trailers of another kind" ("te", "gzip");
  none "two hosts" (List.remove_assoc ":authority" usual @ [ ("host", "a"); ("host", "b") ]);
  none "a line break in the path" ((":path", "/a\r\nb") :: List.remove_assoc ":path" usual);
  none "a space in the path" ((":path", "/a b") :: List.remove_assoc ":path" usual);
  none "no path" ((":path", "a") :: List.remove_assoc ":path" usual)

(* So many bytes have to come. *)
let length (req : Http.request) =
  match Headers.get_all req.headers "content-length" with
  | [] -> None
  | [ value ] -> ( match Headers.number value with Some n -> Some n | None -> raise Malformed)
  | _ -> raise Malformed

let%test_unit "how long its body is" =
  let length value = length ((made ()) (usual @ List.map (fun v -> ("content-length", v)) value)) in
  Hunt_unit.check "nobody says" (length [] = None && length [ "12" ] = Some 12);
  List.iter (fun value -> Hunt_unit.check_raises "no number, or two" (( = ) Malformed) (fun () -> ignore (length value))) [ [ "0x1" ]; [ "-1" ]; [ "1"; "1" ]; [ "" ] ]
