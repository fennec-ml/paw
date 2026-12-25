(* Https_client. *)
open Https_client

(* what comes of calling a server that says [says], whatever it is asked, and does not end the connection unless it [ends] *)
let told_ ?(ends = false) ?(patience = 5.) ?at_most ?(meth = "GET") says =
  let serves flow =
    ignore (Eio.Flow.single_read flow (Cstruct.create 4096));
    Eio.Flow.copy_string says flow;
    if not ends then Eio.Fiber.await_cancel ()
  in
  Wire.run serves @@ fun ~net ~port ->
  match request ~net ~patience ?at_most ~meth (Printf.sprintf "http://127.0.0.1:%d/" port) with
  | { status; body; _ } -> Printf.sprintf "%d %S" status body
  | exception Failure why -> (
    let named = Printf.sprintf "127.0.0.1:%d " port in
    match Hunt_unit.contains why named with true -> String.sub why (String.length named) (String.length why - String.length named) | false -> why)

let%test_unit "an answer is read to its end, wherever that is [budget 500ms: real connections]" =
  let says what ?ends ?meth ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?meth ("HTTP/1.1 " ^ answer)) in
  says "with a length" ~expected:{|200 "ok"|} "200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "told twice" ~expected:{|200 "ok"|} "200 OK\r\ncontent-length: 2, 2\r\n\r\nok";
  says "in chunks" ~expected:{|200 "hello world"|} "200 OK\r\nTransfer-Encoding: Chunked\r\n\r\n5;x=y\r\nhello\r\n6 \r\n world\r\n0\r\nSum: 1\r\n\r\n";
  says "until the end" ~ends:true ~expected:{|200 "to here"|} "200\r\n\r\nto here";
  says "after others" ~expected:{|200 "ok"|} "100 Continue\r\n\r\nHTTP/1.1 103 Early Hints\r\nLink: </a.css>\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
  says "with nothing in it" ~expected:{|204 ""|} "204 No Content\r\n\r\n";
  says "nothing new" ~expected:{|304 ""|} "304 Not Modified\r\nContent-Length: 5\r\n\r\n";
  says "only its head" ~meth:"HEAD" ~expected:{|200 ""|} "200 OK\r\nContent-Length: 5\r\n\r\n";
  says "that it is not there" ~expected:{|404 "no"|} "404 Not Found\r\nContent-Length: 2\r\n\r\nno"

let%test_unit "one that is not whole is none, and says why [budget 1s: real connections]" =
  let says what ?ends ?patience ?at_most ~expected answer = Hunt_unit.check_eq what ~expected ~got:(told_ ?ends ?patience ?at_most answer) in
  let ok = "HTTP/1.1 200 OK\r\n" and ends = true in
  let chunked = ok ^ "Transfer-Encoding: chunked\r\n\r\n" and room = "has an answer of more than 10 bytes, which is all that is taken here" in
  says "nothing" ~ends "" ~expected:"has ended the connection without an answer";
  says "nothing, and stays" ~patience:0.02 "" ~expected:"has sent nothing for 0.02 s";
  says "half of the head" ~ends (ok ^ "Content-Le") ~expected:"has ended the connection without an answer";
  says "half of it" ~ends (ok ^ "Content-Length: 500\r\n\r\n{\"token\":") ~expected:"has cut off its answer, after 9 of 500 bytes";
  says "half of a chunk" ~ends (chunked ^ "5\r\nhello\r\n6\r\n wo") ~expected:"has cut off its answer, after 8 bytes";
  says "no last chunk" ~ends (chunked ^ "5\r\nhello\r\n") ~expected:"has cut off its answer, after 5 bytes";
  says "too much, as it says" ~at_most:10 (ok ^ "Content-Length: 11\r\n\r\n") ~expected:room;
  says "too much in chunks" ~at_most:10 (chunked ^ "5\r\nhello\r\nffffff\r\n") ~expected:room;
  says "too much without a word" ~at_most:10 (ok ^ "\r\nhello world") ~expected:room;
  says "two lengths" (ok ^ "Content-Length: 5\r\nContent-Length: 6\r\n\r\n") ~expected:{|sends an answer without a length: "5, 6"|};
  says "no length" (ok ^ "Content-Length: many\r\n\r\n") ~expected:{|sends an answer without a length: "many"|};
  says "a chunk without one" (chunked ^ "hello\r\n") ~expected:{|sends a chunk without a length: "hello"|};
  says "a longer chunk" (chunked ^ "2\r\nhello\r\n") ~expected:"sends a chunk that is longer than it says";
  says "packed" (ok ^ "Transfer-Encoding: gzip, chunked\r\n\r\n") ~expected:"sends its answer as gzip, chunked, which is not understood here";
  says "of another protocol" "220 mail.example.com ESMTP\r\n" ~expected:{|speaks no HTTP here: it begins with "220 mail.example.com ESMTP"|};
  says "headers without an end" (ok ^ String.concat "" (List.init 9 (fun _ -> "A: " ^ String.make 8000 'a' ^ "\r\n"))) ~expected:"sends more than 64 KB of headers";
  says "a line without an end" (ok ^ "A: " ^ String.make 70_000 'a') ~expected:"sends a line of more than 64 KB";
  says "hints without an end" (String.concat "" (List.init 3000 (fun _ -> "HTTP/1.1 103 Early\r\n\r\n"))) ~expected:"sends more than 64 KB of headers"

let%test_unit "one that has come counts, also when the server takes no more [budget 500ms: ten megabytes that nobody takes]" =
  let serves flow = Eio.Flow.copy_string "HTTP/1.1 413 Too Large\r\nContent-Length: 0\r\n\r\n" flow; Eio.Fiber.await_cancel () in
  Wire.run serves @@ fun ~net ~port ->
  let answer = request ~net ~meth:"PUT" ~body:(String.make 10_000_000 'x') (Printf.sprintf "http://127.0.0.1:%d/" port) in
  Hunt_unit.check "it does not wait for the rest to go" (answer.status = 413)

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
  let ask ?(meth = "GET") ?(headers = []) ?(body = "") () = asked (place "https://example.com:8443/a") ~meth ~headers ~body in
  Hunt_unit.check_eq "nothing said" ~got:(ask ())
    ~expected:"GET /a HTTP/1.1\r\nHost: example.com:8443\r\nUser-Agent: paw\r\nConnection: close\r\n\r\n";
  Hunt_unit.check_eq "each header once" ~got:(ask ~meth:"POST" ~headers:[ ("user-agent", "shop"); ("content-length", "7"); ("X-Id", "1") ] ~body:"{}" ())
    ~expected:"POST /a HTTP/1.1\r\nHost: example.com:8443\r\nuser-agent: shop\r\nX-Id: 1\r\nConnection: close\r\nContent-Length: 2\r\n\r\n{}";
  Hunt_unit.check "a POST with nothing in it says so" (Hunt_unit.contains (ask ~meth:"POST" ()) "Content-Length: 0\r\n");
  let refused what words ask = Hunt_unit.check_raises what (fun e -> e = Failure words) ask in
  refused "a header in a header" "the header X-Id has a line break in it" (ask ~headers:[ ("X-Id", "1\r\nX-Admin: 1") ]);
  refused "a header in a name" {|"X-Id: 1\r\nX-Admin" is no name of a header|} (ask ~headers:[ ("X-Id: 1\r\nX-Admin", "1") ]);
  refused "a method that is none" {|"GET /admin HTTP/1.1\r\nX:" is no method|} (ask ~meth:"GET /admin HTTP/1.1\r\nX:")
