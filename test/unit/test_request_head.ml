(* Request_head. *)
open Request_head

let read_ text = read ~patience:Patience.none (Eio.Buf_read.of_string text) (Http_parse.make_out ())
let get headers = "GET /den?x=1 HTTP/1.1\r\nHost: a.example:80\r\n" ^ headers ^ "\r\n"
let goes_on_ text = match read_ text with Head head -> goes_on head | _ -> false

let%test "what stands there" = read_ (get "A:  b \r\n") = Head { meth = "GET"; target = "/den?x=1"; version = "HTTP/1.1"; headers = [ ("Host", "a.example:80"); ("A", "b") ] }
let%test "an empty line before it is passed over, and not two" = (match read_ ("\r\n" ^ get "") with Head _ -> true | _ -> false) && (match read_ ("\r\n\r\n" ^ get "") with Refused (400, _) -> true | _ -> false)
let%test "nothing, or only an empty line, is the end" = read_ "" = End && read_ "\r\n" = End
let%test "one that breaks off" = match read_ "GET / HT" with Refused (400, _) -> true | _ -> false

let%test_unit "one that is too large" =
  let refused text = match read_ text with Refused (431, _) -> true | _ -> false in
  Hunt_unit.check "a long header" (refused (get ("Cookie: " ^ String.make 70_000 'x' ^ "\r\n")) || refused ("GET /" ^ String.make 70_000 'x'));
  Hunt_unit.check "without an end" (refused ("GET /" ^ String.make 70_000 'x'));
  Hunt_unit.check "many" (refused (get (String.concat "" (List.init 200 (Printf.sprintf "X-%d: 1\r\n")))))

let%test_unit "whether another one can follow" =
  let is what expected text = Hunt_unit.check what (goes_on_ text = expected) in
  is "HTTP/1.1" true (get "");
  is "it says no" false (get "Connection: Close\r\n");
  is "among others" false (get "Connection: x, close\r\n");
  is "in a second line" false (get "Connection: x\r\nConnection: close\r\n");
  is "something that only has it in it" true (get "Connection: closed-captions\r\n");
  is "HTTP/1.0" false "GET / HTTP/1.0\r\n\r\n";
  is "HTTP/1.0 that says yes" true "GET / HTTP/1.0\r\nConnection: Keep-Alive\r\n\r\n"

let%test "for the app" =
  match read_ (get "") with
  | Head head ->
    let req = to_request ~scheme:"https" ~remote_ip:(Some "::1") head in
    req.host = "a.example" && req.path = "/den" && req.query_string = "x=1" && req.scheme = "https" && req.meth = GET
  | _ -> false
