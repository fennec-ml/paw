(* Client_request. *)
open Client_request

let%test_unit "where a URL leads to" =
  let look url = match place url with
    | { secure; host; port; authority; target } -> Printf.sprintf "%s %s %d %s %s" (if secure then "TLS" else "plain") host port authority target
    | exception Failure why -> why
  in
  let leads url expected = Hunt_unit.check_eq url ~expected ~got:(look url) in
  leads "https://example.com" "TLS example.com 443 example.com /";
  leads "HTTP://example.com:8080/a?b=c#d" "plain example.com 8080 example.com:8080 /a?b=c";
  leads "https://example.com?x=1" "TLS example.com 443 example.com /?x=1";
  leads "https://example.com:/a:b/@c" "TLS example.com 443 example.com /a:b/@c";
  leads "http://[::1]:8080/a" "plain ::1 8080 [::1]:8080 /a";
  leads "https://[2001:db8::1]" "TLS 2001:db8::1 443 [2001:db8::1] /";
  leads "https://example.com/two words/é" "TLS example.com 443 example.com /two%20words/%C3%A9";
  let wants = "a URL to call begins with https:// or http://, and this one with " in
  leads "example.com/a?key=secret" (wants ^ {|"example.com"|});
  leads "ftp://example.com" (wants ^ {|"ftp"|});
  leads "https:/example.com" (wants ^ {|"https"|});
  leads "me:secret@example.com" (wants ^ {|"me"|});
  leads "https://me:secret@example.com/" "a URL to call has no user in it: that belongs into the header Authorization";
  leads "https://example.com:http/" {|"http" is no port|};
  leads "https:///a" {|"" is no host that can be called (one with other letters is written as xn--…)|};
  leads "https://example.com/a\r\nX: y" "a URL to call has no line break in it, and no other control character"

let%test_unit "what is asked" =
  let ask ?(meth = "GET") ?(headers = []) ?(body = "") () = let body = Text body in
    head (place "https://example.com:8443/a") ~meth ~headers ~connection:"close" ~body in
  Hunt_unit.check_eq "nothing said" ~got:(ask ())
    ~expected:"GET /a HTTP/1.1\r\nHost: example.com:8443\r\nUser-Agent: paw\r\nConnection: close\r\n\r\n";
  Hunt_unit.check_eq "each header once" ~got:(ask ~meth:"POST" ~headers:[ ("user-agent", "shop"); ("content-length", "7"); ("X-Id", "1") ] ~body:"{}" ())
    ~expected:"POST /a HTTP/1.1\r\nHost: example.com:8443\r\nuser-agent: shop\r\nX-Id: 1\r\nConnection: close\r\nContent-Length: 2\r\n\r\n";
  Hunt_unit.check "a POST with nothing in it says so" (Hunt_unit.contains (ask ~meth:"POST" ()) "Content-Length: 0\r\n");
  let refused what words ask = Hunt_unit.check_raises what (fun e -> e = Failure words) ask in
  refused "a header in a header" "the header X-Id has a line break in it" (ask ~headers:[ ("X-Id", "1\r\nX-Admin: 1") ]);
  refused "a header in a name" {|"X-Id: 1\r\nX-Admin" is no name of a header|} (ask ~headers:[ ("X-Id: 1\r\nX-Admin", "1") ]);
  refused "a method that is none" {|"GET /admin HTTP/1.1\r\nX:" is no method|} (ask ~meth:"GET /admin HTTP/1.1\r\nX:")

let%test_unit "where an answer leads on to" =
  let from = place "https://example.com:8443/a/b/c?d=e" in
  let leads location expected = Hunt_unit.check_eq location ~expected ~got:(follow from location) in
  let here = "https://example.com:8443" in
  leads "https://other.example/x" "https://other.example/x";
  leads "http://other.example/x#y" "http://other.example/x";
  leads "//other.example/x" "https://other.example/x";
  leads "/x?y=/z" (here ^ "/x?y=/z");
  leads "x" (here ^ "/a/b/x");
  leads "./x" (here ^ "/a/b/x");
  leads "../x" (here ^ "/a/x");
  leads "../../../../x" (here ^ "/x");
  leads ".." (here ^ "/a/");
  leads "x/." (here ^ "/a/b/x/");
  leads "?y=z:1" (here ^ "/a/b/c?y=z:1");
  leads "" (here ^ "/a/b/c?d=e");
  leads "x/y:z" (here ^ "/a/b/x/y:z")

let%test_unit "a body goes out as it is read" =
  let out body = let text = Buffer.create 100 in send_body (Eio.Flow.buffer_sink text) body; Buffer.contents text in
  let source text = Body.of_string text in
  Hunt_unit.check_eq "nobody knows how long" ~expected:"5\r\nhello\r\n0\r\n\r\n" ~got:(out (Source { length = None; source = source "hello" }));
  Hunt_unit.check_eq "so long" ~expected:"hello" ~got:(out (Source { length = Some 5; source = source "hello" }));
  Hunt_unit.check_eq "no more than it says" ~expected:"hell" ~got:(out (Source { length = Some 4; source = source "hello" }));
  Hunt_unit.check_raises "less" (fun e -> e = Failure "a body of 6 bytes to send ended after 5") (fun () -> ignore (out (Source { length = Some 6; source = source "hello" })))
