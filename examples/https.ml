(* HTTPS, with a certificate that comes by itself, or with one that you have: https.exe [CERTIFICATE KEY]

   Both names have to lead to this machine, at the ports 80 and 443. In development nothing is ordered, and this is plain HTTP. To see there
   what only happens with https, run it with PAW_DEV_TLS=on: it makes a certificate for localhost, which a browser warns of. *)

(* Paw.serve sends whoever comes with plain HTTP to https. This has browsers remember that for a year, once there is a certificate. *)
let only_https = if Paw.Setting.is_dev () then Paw.pass else Paw.Force_https.make ~hsts:31536000 ()

let app =
  Paw.endpoint ~hosts:[ "example.com"; "www.example.com" ] ()
  |> Paw.use only_https
  |> Paw.get "/" (fun c -> Paw.text ("This is " ^ Paw.Conn.scheme c) c)

let () =
  match Sys.argv with
  | [| _; cert; key |] -> Paw.serve ~tls:(Paw.Tls_termination.of_files ~cert ~key) [ app ]
  | _ ->
    (* certificates have to outlive the server: in a container this folder is a volume *)
    let store = Paw.Cert_store.file ~dir:"/var/lib/example/acme" in
    Paw.serve ~acme:(Paw.Acme.auto ~email:"ops@example.com" ~store ()) [ app ]
