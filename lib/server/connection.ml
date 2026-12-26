(* One connection, from its beginning to its end. *)

let serve (dispatch : Dispatch.t) ?https ?(proxied = false) socket address =
  let remote_ip = match address with `Tcp (ip, _) -> Some (Ip.to_string ip) | `Unix _ -> None in
  let serve peer =
    let patience = Peer.patience peer dispatch.patience in
    let remote_ip = if not proxied then remote_ip else
      match Patience.wait patience (fun () -> Proxy_protocol.read peer) with
      | Some from -> Option.fold from ~none:remote_ip ~some:Option.some
      | None | (exception (End_of_file | Eio.Time.Timeout)) -> raise Peer.Gone
    in
    (* a client that knows it beforehand may begin with HTTP/2 without TLS, too, as a proxy does *)
    let answer ~scheme ?(is_http2 = false) ~write ~is_empty flow =
      let r = Eio.Buf_read.of_flow flow ~max_size:max_int (* whoever reads has a limit of its own *) in
      let http2 () = Eio.Switch.run @@ fun sw -> Eio.Buf_write.with_flow flow @@ fun w -> Http2.serve dispatch ~sw ~peer ~scheme ~remote_ip flow r w in
      if is_http2 then begin http2 (); Poller.Over end else Http1.serve dispatch ~patience ~peer ~write ~is_empty ~scheme ~remote_ip ~http2 flow r
    in
    match https with
    | None -> answer ~scheme:"http" ~write:(Peer.write peer) ~is_empty:(fun () -> true) (Peer.flow peer)
    | Some https -> (
      (* A client that is not up to TLS, wants a name that there is no certificate for, or does not come to an end is let go. The name is
         in the first thing that it says. *)
      let begun () =
        let wanted = Sni.host_of_client_hello (Peer.beginning peer ~whole:Sni.is_whole) in
        Option.map (fun certificate -> Tls_flow.serve certificate peer) (Https.certificate https wanted)
      in
      match Patience.wait patience begun with
      | Some tls -> answer ~scheme:"https" ~is_http2:(Tls_flow.is_http2 tls) ~write:(Tls_flow.write tls) ~is_empty:(fun () -> Tls_flow.is_empty tls) (Tls_flow.flow tls)
      | None -> Over
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ -> Over)
  in
  Peer.with_ ~patience:dispatch.patience socket serve

(* a page that is left while it loads *)
let rec is_client_gone = function
  | End_of_file | Peer.Gone -> true
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> true
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((EPIPE | ECONNRESET | ECONNABORTED | ENOTCONN | ETIMEDOUT), _, _)), _) -> true
  | Eio.Exn.Multiple several -> List.for_all (fun (e, _) -> is_client_gone e) several
  | _ -> false

let%test "a client that has left is no failure" =
  is_client_gone End_of_file && is_client_gone (Eio.Net.err (Connection_reset (Eio_unix.Unix_error (Unix.ECONNRESET, "read", "")))) && not (is_client_gone (Failure "Broken pipe"))
