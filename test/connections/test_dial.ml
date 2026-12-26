(* Dial. *)
open Dial

let told f = match f () with () -> "all is well" | exception Failure why -> why

(* [dial ~addresses use]: as {!connect}, but time goes by itself, and each connection is what [addresses] says *)
let beside test =
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now ->
  let net = Eio_mock.Net.make "net" in
  test ~sleep ~now (fun addresses use ->
      Eio_mock.Net.on_getaddrinfo net [ `Return (List.map (fun _ -> `Tcp (Eio.Net.Ipaddr.V4.loopback, 80)) addresses) ];
      Eio_mock.Net.on_connect net addresses;
      Eio.Switch.run @@ fun sw ->
      let t = on ~sw ~sleep ~net ~patience:30. ~host:"shop.test" ~port:80 () in
      explained t (fun () -> use t))

let%test_unit "one that says nothing is given up, and not one that takes hours" =
  beside @@ fun ~sleep ~now dial ->
  let server = Eio_mock.Flow.make "server" and heard = ref 0 in
  let after seconds what = `Run (fun () -> sleep seconds; what) in
  Eio_mock.Flow.on_read server (List.init 360 (fun _ -> after 20. "a") @ [ after 40. "b" ]);
  let listen t = while true do heard := !heard + Eio.Flow.single_read (flow t) (Cstruct.create 10) done in
  Hunt_unit.check_eq "silent" ~expected:"shop.test:80 has sent nothing for 30 s" ~got:(told (fun () -> dial [ `Return server ] listen));
  Hunt_unit.check "after two hours, in which a letter came now and then" (!heard = 360 && now () = 7230.);
  Eio_mock.Flow.on_copy_bytes server (List.init 100 (fun _ -> after 20. 5) @ [ after 40. 5 ]);
  Eio_mock.Flow.on_read server [ after 2000. "taken"; `Run Eio.Fiber.await_cancel ];
  let send t = Eio.Flow.copy_string (String.make 600 'x') (flow t) in
  let answer t = Eio.Fiber.first (fun () -> send t; Eio.Fiber.await_cancel ()) (fun () -> listen t) in
  Hunt_unit.check_eq "deaf" ~expected:"shop.test:80 has taken nothing for 30 s" ~got:(told (fun () -> dial [ `Return server ] answer));
  Hunt_unit.check "what is sent goes on, also while an answer is awaited" (!heard = 365);
  Eio_mock.Flow.on_read server [ `Return "half of it" ];
  Hunt_unit.check_eq "ended" ~expected:"shop.test:80 has ended the connection" ~got:(told (fun () -> dial [ `Return server ] listen))

let%test_unit "of several addresses it is the first that answers" =
  beside @@ fun ~sleep:_ ~now dial ->
  let server = Eio_mock.Flow.make "server" and silent = `Run Eio.Fiber.await_cancel in
  let because code = Eio_unix.Unix_error (code, "connect", "") in
  let refused = `Raise (Eio.Net.err (Connection_failure (Refused (because ECONNREFUSED)))) in
  let far = `Raise (Eio.Exn.create (Eio.Exn.X (because EHOSTUNREACH))) in
  let took what seconds addresses outcome =
    let began = now () in
    Hunt_unit.check_eq what ~expected:outcome ~got:(told (fun () -> dial addresses ignore));
    Hunt_unit.check_eq (what ^ ", the time") ~show:string_of_float ~expected:seconds ~got:(now () -. began)
  in
  took "one that hangs is left behind" 0.25 [ silent; `Return server ] "all is well";
  took "one that is not there at once" 0. [ far; refused; `Return server ] "all is well";
  took "none is there" 0. [ far; refused ] "shop.test:80 cannot be reached: nobody listens there";
  took "none answers" 30. [ silent; silent ] "shop.test:80 does not answer";
  took "no address" 0. [] "shop.test has no address: there is no server of this name, or nobody here who can be asked for it"

let%test_unit "where a user says, only the internet is called" =
  let ours = `Tcp (Eio.Net.Ipaddr.V4.loopback, 80) and theirs = `Tcp (Eio.Net.Ipaddr.of_raw "\008\008\008\008", 80) in
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now:_ ->
  let net = Eio_mock.Net.make "net" in
  let call addresses =
    Eio_mock.Net.on_getaddrinfo net [ `Return addresses ];
    Eio_mock.Net.on_connect net [ `Return (Eio_mock.Flow.make "server") ];
    Eio.Switch.run @@ fun sw ->
    match address (on ~sw ~sleep ~net ~patience:30. ~public:true ~host:"hook.test" ~port:80 ()) with address -> address | exception Failure why -> why
  in
  Hunt_unit.check_eq "a name that leads to this machine" ~expected:"hook.test is in a private network, and only the internet is called here" ~got:(call [ ours ]);
  Hunt_unit.check_eq "one that leads to both" ~expected:"8.8.8.8" ~got:(call [ ours; theirs ])

let%test_unit "TLS is for the server that was meant [budget 500ms: shakes hands]" =
  let certificate = Tls_termination.self_signed ~hosts:[ "localhost" ] () in
  let own = match (Paw_tls.Config.of_server (Tls_termination.config certificate)).own_certificates with `Single (one :: _, _) -> one | _ -> assert false in
  let authenticator = X509.Authenticator.cert_fingerprint ~time:(fun () -> None) ~hash:`SHA256 ~fingerprint:(X509.Certificate.fingerprint `SHA256 own) in
  Wire.run (fun flow ->
      let flow = Paw_tls.Tls_eio.server_of_flow (Tls_termination.config certificate) flow in
      Eio.Flow.copy_string (Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:100 flow) ^ ", too\n") flow)
  @@ fun ~net ~port ->
  let greet ?authenticator host =
    told @@ fun () ->
    connect ~net ~host ~port @@ fun server ->
    let server = secure ?authenticator server in
    Eio.Flow.copy_string "hello\n" (flow server);
    failwith (Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:100 (flow server)))
  in
  Hunt_unit.check_eq "for it" ~expected:"hello, too" ~got:(greet ~authenticator "localhost");
  let refused what got = Hunt_unit.check what (Hunt_unit.contains got "has a certificate that is not accepted: ") in
  refused "of nobody that this machine trusts" (greet "localhost");
  refused "for another name" (greet ~authenticator "127.0.0.1")

let%test_unit "one that speaks no TLS [budget 200ms: a real connection]" =
  Wire.run (fun flow -> Eio.Flow.copy_string "220 mail.example.com ESMTP\r\n" flow; Eio.Fiber.await_cancel ()) @@ fun ~net ~port ->
  let got = told (fun () -> connect ~net ~host:"127.0.0.1" ~port (fun server -> ignore (secure server))) in
  Hunt_unit.check_eq "said" ~expected:(Printf.sprintf {|127.0.0.1:%d speaks no TLS here: it begins with "220 mail.example.com ESMTP\r\n"|} port) ~got
