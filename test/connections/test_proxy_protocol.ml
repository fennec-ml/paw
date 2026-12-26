(* Proxy_protocol. *)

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
  Hunt_unit.check "it knows the client" (Hunt_unit.contains (ask "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n") "from 203.0.113.7");
  Hunt_unit.check "or that there is none" (Hunt_unit.contains (ask "PROXY UNKNOWN\r\n") "from nobody");
  Hunt_unit.check "who comes by himself is let go" (ask "" = "")
