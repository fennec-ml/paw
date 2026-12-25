(* Http2_request. *)
open Http2_request

let usual_ = [ (":method", "GET"); (":scheme", "https"); (":authority", "Example.com:443"); (":path", "/a%20b?c=d") ]
let made_ = to_request ~scheme:"https" ~remote_ip:None

let%test "it is a request like others" =
  let req = made_ (usual_ @ [ ("cookie", "a=1"); ("accept", "*/*"); ("cookie", "b=2") ]) in
  req.meth = GET && req.path = "/a%20b" && req.query_string = "c=d" && req.host = "example.com" && req.version = "HTTP/2.0"
  && Headers.get_all req.headers "cookie" = [ "a=1; b=2" ]
  && Headers.get req.headers "host" = Some "Example.com:443"

let%test "a proxy may say the host as HTTP/1 does" = (made_ (List.remove_assoc ":authority" usual_ @ [ ("host", "example.com") ])).host = "example.com"

let%test_unit "what is not whole, or can be read in two ways, is none" =
  let none what headers = Hunt_unit.check_raises what (( = ) Malformed) (fun () -> ignore (made_ headers)) in
  List.iter (fun name -> none ("without " ^ name) (List.remove_assoc name usual_)) [ ":method"; ":scheme"; ":authority"; ":path" ];
  List.iter (fun header -> none ("twice " ^ fst header) (header :: usual_)) usual_;
  let with_ what header = none what (usual_ @ [ header ]) in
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
  none "two hosts" (List.remove_assoc ":authority" usual_ @ [ ("host", "a"); ("host", "b") ]);
  none "a line break in the path" ((":path", "/a\r\nb") :: List.remove_assoc ":path" usual_);
  none "a space in the path" ((":path", "/a b") :: List.remove_assoc ":path" usual_);
  none "no path" ((":path", "a") :: List.remove_assoc ":path" usual_)

let%test_unit "how long its body is" =
  let length value = length (made_ (usual_ @ List.map (fun v -> ("content-length", v)) value)) in
  Hunt_unit.check "nobody says" (length [] = None && length [ "12" ] = Some 12);
  List.iter (fun value -> Hunt_unit.check_raises "no number, or two" (( = ) Malformed) (fun () -> ignore (length value))) [ [ "0x1" ]; [ "-1" ]; [ "1"; "1" ]; [ "" ] ]
