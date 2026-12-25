(* Ws_handshake. *)
open Ws_handshake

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

let ask ?(meth = Http.GET) ?(version = "HTTP/1.1") ?(without = "") more =
  let usual =
    [ ("Connection", "keep-alive, Upgrade"); ("Upgrade", "WebSocket"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==") ]
  in
  let changed = List.map fst more in
  let headers = List.filter (fun (name, _) -> name <> without && not (List.mem name changed)) usual @ more in
  answer (Http.make_request ~meth ~path:"/ws" ~version ~headers ())

let%test "what the RFC has as its example" =
  match ask [] with Ok (`No, headers) -> Headers.get headers "sec-websocket-accept" = Some "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" | _ -> false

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
