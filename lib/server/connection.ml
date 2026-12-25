(* One connection, from its beginning to its end. *)

(* An answer may leave in several writes. The system would hold each back until the client has confirmed the one before (Nagle's
   algorithm), and the client delays that, for up to 100 ms on macOS and 40 ms on Linux. They leave in as few as they can already. *)
let no_delay socket =
  Option.iter
    (fun fd -> try Eio_unix.Fd.use_exn "tcp-nodelay" fd (fun fd -> Unix.setsockopt fd Unix.TCP_NODELAY true) with Unix.Unix_error _ -> ())
    (Eio_unix.Resource.fd_opt socket)

let serve (dispatch : Dispatch.t) ?https ?(proxied = false) socket address =
  let remote_ip = match address with `Tcp (ip, _) -> Some (Ip.to_string ip) | `Unix _ -> None in
  try
    Eio.Switch.run @@ fun sw ->
    let peer = Peer.watched ~sw ~timeout:dispatch.patience.timeout socket in
    let remote_ip = if not proxied then remote_ip else
      match Patience.wait dispatch.patience (fun () -> Proxy_protocol.read peer) with
      | Some from -> Option.fold from ~none:remote_ip ~some:Option.some
      | None | (exception (End_of_file | Eio.Time.Timeout)) -> raise Peer.Gone
    in
    (* a client that knows it beforehand may begin with HTTP/2 without TLS, too, as a proxy does *)
    let answer ~scheme ?(is_http2 = false) flow =
      let r = Eio.Buf_read.of_flow flow ~max_size:max_int (* whoever reads has a limit of its own *) in
      Eio.Buf_write.with_flow flow @@ fun w ->
      let http2 () = Http2.serve dispatch ~sw ~peer ~scheme ~remote_ip flow r w in
      if is_http2 then http2 () else match Http1.serve dispatch ~sw ~peer ~scheme ~remote_ip flow r w with `Ended -> () | `Http2 -> http2 ()
    in
    match https with
    | None -> answer ~scheme:"http" (Peer.flow peer)
    | Some https -> (
      (* A client that is not up to TLS, wants a name that there is no certificate for, or does not come to an end is let go. The name is
         in the first thing that it says. *)
      let begun () =
        let wanted = Sni.host_of_client_hello (Peer.beginning peer ~whole:Sni.is_whole) in
        Option.map (fun certificate -> Tls_eio.server_of_flow certificate (Peer.flow peer)) (Https.certificate https wanted)
      in
      match Patience.wait dispatch.patience begun with
      | Some flow ->
        let is_http2 = match Tls_eio.epoch flow with Ok { alpn_protocol = Some "h2"; _ } -> true | _ -> false in
        answer ~scheme:"https" ~is_http2 (flow :> Peer.socket)
      | None -> ()
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception _ -> ())
  with Peer.Gone -> ()

(* a page that is left while it loads *)
let rec is_client_gone = function
  | End_of_file | Peer.Gone -> true
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> true
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((EPIPE | ECONNRESET | ECONNABORTED | ENOTCONN | ETIMEDOUT), _, _)), _) -> true
  | Eio.Exn.Multiple several -> List.for_all (fun (e, _) -> is_client_gone e) several
  | _ -> false
