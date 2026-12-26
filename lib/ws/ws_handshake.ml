(* From a request of HTTP/1.1 to a websocket (RFC 6455 §4.2). *)

type compressed = [ `No | `Each | `Together ]

(* What the client offers (RFC 7692 §7.1), and what it is told. It has to begin each of its messages anew, which spares us an inflater
   for every connection. We do so if it wants that. One that has room only for a smaller window gets nothing compressed: of several
   offers the first that can be met counts. *)
let compression offers =
  let meets offer =
    match List.map (fun part -> String.lowercase_ascii (String.trim part)) (String.split_on_char ';' offer) with
    | "permessage-deflate" :: wishes when not (List.exists (String.starts_with ~prefix:"server_max_window_bits") wishes) ->
      Some
        (if List.mem "server_no_context_takeover" wishes then (`Each, "permessage-deflate; server_no_context_takeover; client_no_context_takeover")
         else (`Together, "permessage-deflate; client_no_context_takeover"))
    | _ -> None
  in
  if not !Deflate.enabled then (`No, "")
  else Option.value (List.find_map meets (List.concat_map (String.split_on_char ',') offers)) ~default:(`No, "")

let%test_unit "a websocket is compressed as the client can take it" =
  let is what offers agreed = Hunt_unit.check what (compression offers = agreed) in
  let together = (`Together, "permessage-deflate; client_no_context_takeover") in
  is "as browsers offer it" [ "permessage-deflate; client_max_window_bits" ] together;
  is "each by itself" [ "permessage-deflate; server_no_context_takeover" ] (`Each, "permessage-deflate; server_no_context_takeover; client_no_context_takeover");
  is "no room for a whole window" [ "permessage-deflate; server_max_window_bits=10" ] (`No, "");
  is "but a second offer without that" [ "permessage-deflate; server_max_window_bits=10, permessage-deflate" ] together;
  is "and in a second line" [ "x-webkit-deflate-frame"; "Permessage-Deflate" ] together;
  is "nothing that is known" [ "x-webkit-deflate-frame" ] (`No, "");
  is "nothing" [] (`No, "")

let is_key key = String.length key = 24 && match Base64.decode key with Ok key -> String.length key = 16 | Error _ -> false

(* What is no browser says no origin, and has nobody's cookies but its own. The port does not matter: cookies know none, either. *)
let may_come ~host ~origins req =
  match (Origin.of_request req, origins) with
  | None, _ -> true
  | Some origin, None -> Origin.host origin = Some host
  | Some origin, Some origins -> Origin.is_among origins origin

let agree protocols (req : Http.request) =
  let offered = List.concat_map (fun line -> List.map String.trim (String.split_on_char ',' line)) (Headers.get_all req.headers "sec-websocket-protocol") in
  List.find_opt (fun protocol -> List.mem protocol offered) protocols

type agreed = { compressed : compressed; protocol : string option; headers : Headers.t }

let answer ?origins ?(protocols = []) ~host (req : Http.request) =
  let refuse ?(headers = []) status why = Error (Http.text ~status ~headers why) in
  let has = Headers.has_token req.headers in
  if req.meth <> GET || req.version = "HTTP/1.0" || not (has "upgrade" "websocket" && has "connection" "upgrade") then
    refuse 426 "This address is for websockets" ~headers:[ ("upgrade", "websocket"); ("sec-websocket-version", "13") ]
  else if Headers.get req.headers "sec-websocket-version" <> Some "13" then refuse 426 "This is no version 13 of websockets" ~headers:[ ("sec-websocket-version", "13") ]
  else if not (may_come ~host ~origins req) then
    refuse 403
      (Printf.sprintf "This websocket is not for pages of %s, only for those of %s" (Option.value (Origin.of_request req) ~default:"")
         (match origins with Some origins -> String.concat ", " (List.map Origin.to_string origins) | None -> host))
  else
    match Headers.get_all req.headers "sec-websocket-key" with
    | [ key ] when is_key key ->
      let compressed, extension = compression (Headers.get_all req.headers "sec-websocket-extensions") in
      let headers = [ ("upgrade", "websocket"); ("connection", "Upgrade"); ("sec-websocket-accept", Ws.accept_key key) ] in
      let headers = if extension = "" then headers else headers @ [ ("sec-websocket-extensions", extension) ] in
      let protocol = agree protocols req in
      Ok { compressed; protocol; headers = headers @ (match protocol with Some name -> [ ("sec-websocket-protocol", name) ] | None -> []) }
    | _ -> refuse 400 "This is no key of a websocket"

let%fixture ask ?(meth = Http.GET) ?(version = "HTTP/1.1") ?(without = "") ?origins ?protocols more =
  let usual =
    [ ("Connection", "keep-alive, Upgrade"); ("Upgrade", "WebSocket"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==") ]
  in
  let changed = List.map fst more in
  let headers = List.filter (fun (name, _) -> name <> without && not (List.mem name changed)) usual @ more in
  answer ?origins:(Option.map (List.map Origin.rule) origins) ?protocols ~host:"a.example.com" (Http.make_request ~meth ~path:"/ws" ~version ~headers ())

let%test "what the RFC has as its example" =
  match ask [] with Ok { compressed = `No; protocol = None; headers } -> Headers.get headers "sec-websocket-accept" = Some "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" | _ -> false

let%test_unit "who comes with something else is told what is missing" =
  let is what status given = Hunt_unit.check what (match given with Error (resp : Http.response) -> resp.status = status | Ok _ -> false) in
  is "a page" 426 (ask ~without:"Upgrade" []);
  is "an Upgrade that is not for this connection" 426 (ask [ ("Connection", "keep-alive") ]);
  is "a protocol whose name only has it in it" 426 (ask [ ("Upgrade", "notwebsocket") ]);
  is "not GET" 426 (ask ~meth:POST []);
  is "HTTP/1.0" 426 (ask ~version:"HTTP/1.0" []);
  is "an old version" 426 (ask [ ("Sec-WebSocket-Version", "8") ]);
  is "no key" 400 (ask ~without:"Sec-WebSocket-Key" []);
  is "one that is too short" 400 (ask [ ("Sec-WebSocket-Key", "dGhl") ]);
  match ask [ ("Sec-WebSocket-Version", "8") ] with
  | Error resp -> Hunt_unit.check "and which version" (Headers.get resp.headers "sec-websocket-version" = Some "13")
  | Ok _ -> ()

let%test_unit "whose pages may open it" =
  let may ?origins origin = match ask ?origins [ ("Origin", origin) ] with Ok _ -> true | Error resp -> resp.status <> 403 in
  Hunt_unit.check "its own, at any port" (may "https://a.example.com" && may "http://A.example.com:8080");
  Hunt_unit.check "no others" (not (List.exists may [ "https://example.com"; "https://b.example.com"; "https://a.example.com.evil.com"; "https://evil.com/a.example.com"; "null"; "" ]));
  let origins = [ "*.example.com"; "[::1]"; "app" ] in
  Hunt_unit.check "those that the app names" (may ~origins "https://b.example.com" && may ~origins "http://[::1]:3000" && may ~origins "capacitor://app");
  Hunt_unit.check "and only those" (not (may ~origins "https://example.com" || may ~origins "null"));
  Hunt_unit.check "all" (may ~origins:[ "*" ] "https://evil.com" && may ~origins:[ "*" ] "null");
  Hunt_unit.check "what is no pattern is told at once" (match Websocket.make ~origins:[ "a b" ] "/ws" ignore (Conn.make (Http.make_request ~meth:GET ~path:"/" ())) with _ -> false | exception Invalid_argument _ -> true)

let%test "the best protocol that both speak" =
  let agreed offered = match ask ~protocols:[ "v2"; "v1" ] offered with Ok { protocol; headers; _ } -> (protocol, Headers.get headers "sec-websocket-protocol") | Error _ -> (Some "refused", None) in
  agreed [ ("Sec-WebSocket-Protocol", "v1, v2") ] = (Some "v2", Some "v2") && agreed [ ("Sec-WebSocket-Protocol", "v0"); ("sec-websocket-protocol", "v1") ] = (Some "v1", Some "v1")
  && agreed [ ("Sec-WebSocket-Protocol", "v0") ] = (None, None) && agreed [] = (None, None)
