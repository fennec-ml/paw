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
         (match origins with Some origins -> String.concat ", " (List.map Host_pattern.to_string origins) | None -> host))
  else
    match Headers.get_all req.headers "sec-websocket-key" with
    | [ key ] when is_key key ->
      let compressed, extension = compression (Headers.get_all req.headers "sec-websocket-extensions") in
      let headers = [ ("upgrade", "websocket"); ("connection", "Upgrade"); ("sec-websocket-accept", Ws.accept_key key) ] in
      let headers = if extension = "" then headers else headers @ [ ("sec-websocket-extensions", extension) ] in
      let protocol = agree protocols req in
      Ok { compressed; protocol; headers = headers @ (match protocol with Some name -> [ ("sec-websocket-protocol", name) ] | None -> []) }
    | _ -> refuse 400 "This is no key of a websocket"
