(* Proxy_protocol. *)
open Proxy_protocol

let from from length = Said { from; length }
let v2_ ?(command = '\x21') kind rest = signature ^ String.make 1 command ^ String.make 1 kind ^ Printf.sprintf "%c%c" (Char.chr (String.length rest lsr 8)) (Char.chr (String.length rest land 255)) ^ rest
let four_ = "\203\000\113\007\010\000\000\001\200\042\001\187"

let%test_unit "in letters and in bytes" =
  let is what text said_ = Hunt_unit.check what (said (text ^ "GET / HTTP/1.1") = said_) in
  is "IPv4" "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n" (from (Some "203.0.113.7") 47);
  is "IPv6" "PROXY TCP6 2001:DB8::7 ::1 51234 443\r\n" (from (Some "2001:db8::7") 38);
  is "nobody knows" "PROXY UNKNOWN\r\n" (from None 15);
  is "bytes" (v2_ '\x11' four_) (from (Some "203.0.113.7") 28);
  is "with more behind the addresses" (v2_ '\x11' (four_ ^ "\x03\x00\x04abcd")) (from (Some "203.0.113.7") 35);
  is "IPv6 in bytes" (v2_ '\x21' (String.make 15 '\000' ^ "\001" ^ String.make 20 '\000')) (from (Some "::1") 52);
  is "the proxy looks whether somebody is there" (v2_ ~command:'\x20' '\x00' "") (from None 16);
  is "a socket that is a file" (v2_ '\x31' (String.make 216 'x')) (from None 232)

let%test_unit "what is none, and what is not whole yet" =
  let wrong what text = Hunt_unit.check what (said text = Wrong) in
  wrong "a request" "GET / HTTP/1.1\r\n";
  wrong "TLS" "\x16\x03\x01";
  wrong "no address" "PROXY TCP4 example.com 198.51.100.1 51234 443\r\n";
  wrong "too few words" "PROXY TCP4 203.0.113.7\r\n";
  wrong "a line without an end" ("PROXY TCP4 " ^ String.make 200 '1');
  wrong "a line that ends otherwise" "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\n";
  wrong "another version" (v2_ ~command:'\x11' '\x11' four_);
  wrong "an address without its end" (v2_ '\x11' "\203\000");
  wrong "longer than any is" (signature ^ "\x21\x11\xff\xff");
  List.iter
    (fun whole -> for n = 0 to String.length whole - 1 do Hunt_unit.check (Printf.sprintf "%d bytes" n) (said (String.sub whole 0 n) = More) done)
    [ "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n"; v2_ '\x11' four_ ]

let%test_unit "a server behind such a proxy" =
  Eio_main.run @@ fun env ->
  let dispatch = Support.dispatch ~timeout:0.05 env (Endpoint.make ~name:"t" () |> Endpoint.get "/" (fun c -> Conn.text c ("from " ^ Option.value (Conn.remote_ip c) ~default:"nobody"))) in
  let ask first =
    Eio.Switch.run @@ fun sw ->
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Fiber.fork ~sw (fun () -> Support.connection dispatch ~proxied:true ours (`Unix ""); Eio.Flow.close ours);
    Eio.Flow.copy_string (first ^ "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n") theirs;
    try Eio.Buf_read.take_all (Eio.Buf_read.of_flow theirs ~max_size:10_000) with Eio.Io _ -> ""
  in
  Hunt_unit.check "it knows the client" (Support.contains (ask "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n") "from 203.0.113.7");
  Hunt_unit.check "or that there is none" (Support.contains (ask "PROXY UNKNOWN\r\n") "from nobody");
  Hunt_unit.check "who comes by himself is let go" (ask "" = "")
