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

let answer (req : Http.request) =
  let refuse ?(headers = []) status why = Error (Http.text ~status ~headers why) in
  let has = Headers.has_token req.headers in
  if req.meth <> GET || req.version = "HTTP/1.0" || not (has "upgrade" "websocket" && has "connection" "upgrade") then
    refuse 426 "This address is for websockets" ~headers:[ ("upgrade", "websocket"); ("sec-websocket-version", "13") ]
  else if Headers.get req.headers "sec-websocket-version" <> Some "13" then refuse 426 "This is no version 13 of websockets" ~headers:[ ("sec-websocket-version", "13") ]
  else
    match Headers.get_all req.headers "sec-websocket-key" with
    | [ key ] when is_key key ->
      let compressed, agreed = compression (Headers.get_all req.headers "sec-websocket-extensions") in
      let headers = [ ("upgrade", "websocket"); ("connection", "Upgrade"); ("sec-websocket-accept", Ws.accept_key key) ] in
      Ok (compressed, if agreed = "" then headers else headers @ [ ("sec-websocket-extensions", agreed) ])
    | _ -> refuse 400 "This is no key of a websocket"
