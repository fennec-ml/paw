(* A connection to another server. What counts is that it goes on, and not how long all of it takes: a large answer over a bad line
   may need an hour. But one that says nothing, or takes nothing, would hold whoever calls it for as long as it likes. *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

let say name fmt = Printf.ksprintf (fun why -> failwith (name ^ " " ^ why)) fmt
let place text ~usual =
  let host, port =
    match String.rindex_opt text ':' with
    | Some i when not (String.contains_from text i ']') -> (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1))
    | _ -> (text, "")
  in
  let host =
    if String.starts_with ~prefix:"[" host && String.ends_with ~suffix:"]" host then String.sub host 1 (String.length host - 2)
    else if String.contains host ':' then say (Printf.sprintf "%S" text) "is no host: an address of IPv6 stands in brackets, as in [::1]:80"
    else host
  in
  if host = "" || String.exists (fun c -> c <= ' ' || c > '~') host then say (Printf.sprintf "%S" host) "is no host that can be called (one with other letters is written as xn--…)";
  match int_of_string_opt port with
  | Some n when n > 0 && n < 65536 -> (host, n)
  | None when port = "" -> (host, usual)
  | _ -> say (Printf.sprintf "%S" port) "is no port"

let because = function
  | Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) -> "nobody listens there"
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (code, _, _)), _) -> Unix.error_message code
  | e -> Printexc.to_string e

module Watched = struct
  type t = {
    socket : flow;
    name : string;
    mutable patience : float;
    mutable silence : float; (* so long it may say nothing *)
    sleep : float -> unit;
    mutable steps : int;
    mutable came : int; (* bytes *)
    mutable writes : bool;
    mutable lost : exn option; (* what the connection ended with *)
    mutable look : Cstruct.t -> unit; (* at what comes next *)
  }

  (* While something is sent, nothing has to come, and the other way round: so a step of either is one of both. *)
  let in_time t patience go_on =
    let rec look () =
      let before = t.steps in
      t.sleep patience;
      if t.steps = before then say t.name "has %s nothing for %g s" (if t.writes then "taken" else "sent") patience;
      look ()
    in
    match if patience = infinity then go_on () else Eio.Fiber.first go_on look with
    | result -> t.steps <- t.steps + 1; result
    | exception ((End_of_file | Eio.Io _) as e) -> t.lost <- Some e; raise e

  let read_methods = []

  let single_read t into =
    let many = in_time t t.silence (fun () -> Eio.Flow.single_read t.socket into) in
    t.came <- t.came + many;
    let look = t.look in
    t.look <- ignore;
    look (Cstruct.sub into 0 many);
    many

  let single_write t what =
    t.writes <- true;
    Fun.protect ~finally:(fun () -> t.writes <- false) (fun () -> in_time t t.patience (fun () -> Eio.Flow.single_write t.socket what))

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown t what = Eio.Flow.shutdown t.socket what
end

let watched : (Watched.t, [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ]) Eio.Resource.handler =
  Eio.Resource.handler (H (Eio.Resource.Close, fun (t : Watched.t) -> Eio.Resource.close t.socket) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Watched)))

type t = { host : string; name : string; address : string; connection : Watched.t; flow : flow }

let flow t = t.flow
let address t = t.address
let fail t fmt = say t.name fmt

(* A name often has an address to which there is no way from here, one of IPv6 above all, or one whose server is down. So the next one
   is tried beside it when it has not answered for a moment, as RFC 8305 wants it. *)
let rec first_of ~sleep ~sw net = function
  | [] -> invalid_arg "Dial.first_of"
  | [ address ] -> (address, Eio.Net.connect ~sw net address)
  | address :: others ->
    let failed, fail = Eio.Promise.create () in
    Eio.Fiber.first
      (fun () -> try (address, Eio.Net.connect ~sw net address) with Eio.Io _ -> Eio.Promise.resolve fail (); Eio.Fiber.await_cancel ())
      (fun () ->
        Eio.Fiber.first (fun () -> sleep 0.25) (fun () -> Eio.Promise.await failed);
        try first_of ~sleep ~sw net others with Eio.Io _ as e -> Eio.Promise.await failed; raise e)

let name ~host ~port = Printf.sprintf (if String.contains host ':' then "[%s]:%d" else "%s:%d") host port
let failed ~host ~port fmt = say (name ~host ~port) fmt

let on ~sw ?(sleep = Eio_unix.sleep) ~net ?(patience = 30.) ?(public = false) ~host ~port () =
  let name = name ~host ~port in
  let address, socket =
    match Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host with
    | [] | (exception Eio.Io _) -> say host "has no address: there is no server of this name, or nobody here who can be asked for it"
    | addresses -> (
      let may_be_called = function `Tcp (address, _) -> (not public) || Ip.is_public address | `Unix _ -> not public in
      let addresses = List.filter may_be_called addresses in
      if addresses = [] then say host "is in a private network, and only the internet is called here";
      match Eio.Fiber.first (fun () -> Some (first_of ~sleep ~sw net addresses)) (fun () -> sleep (Float.min patience 30.); None) with
      | Some (`Tcp (address, _), socket) -> (Ip.to_string (Ip.plain address), (socket :> flow))
      | Some (`Unix path, socket) -> (path, (socket :> flow))
      | None -> say name "does not answer"
      | exception (Eio.Io _ as e) -> say name "cannot be reached: %s" (because e))
  in
  let connection = { Watched.socket; name; patience; silence = patience; sleep; steps = 0; came = 0; writes = false; lost = None; look = ignore } in
  { host; name; address; connection; flow = Eio.Resource.T (connection, watched) }

let explained { connection; name; _ } use =
  match use () with
  | result -> result
  | exception (End_of_file | Eio.Io (Eio.Net.E (Connection_reset _), _)) when connection.lost <> None -> say name "has ended the connection"
  | exception (Eio.Io _ as e) when connection.lost <> None -> say name "cannot be reached any more: %s" (because e)
  | exception Paw_tls.Tls_eio.Tls_failure (`Error (`AuthenticationFailure why)) ->
    say name "has a certificate that is not accepted: %s" (Format.asprintf "%a" X509.Validation.pp_validation_error why)
  | exception Paw_tls.Tls_eio.Tls_failure why -> say name "speaks no TLS that is understood here: %s" (Paw_tls.Engine.string_of_failure why)
  | exception Paw_tls.Tls_eio.Tls_alert why -> say name "does not go on with TLS: %s" (Paw_tls.Packet.alert_type_to_string why)

let connect_ ?sleep ~net ?patience ?public ~host ~port use =
  Eio.Switch.run @@ fun sw ->
  let t = on ~sw ?sleep ~net ?patience ?public ~host ~port () in
  explained t (fun () -> use t)

let connect ~net ?patience ?public ~host ~port use = connect_ ~net ?patience ?public ~host ~port use
let wait_for t patience = t.connection.patience <- patience; t.connection.silence <- patience
let may_be_silent t = t.connection.silence <- infinity
let came t = t.connection.came
let is_lost t = t.connection.lost <> None

external socket_is_quiet : Unix.file_descr -> bool = "paw_socket_is_quiet" [@@noalloc]

let is_quiet t =
  match Eio_unix.Resource.fd_opt t.connection.socket with
  | Some fd -> Eio_unix.Fd.use fd socket_is_quiet ~if_closed:(fun () -> false)
  | None -> true

(* Read once: that takes 30 ms, and another program on macOS. *)
let trusted =
  let known = Atomic.make None in
  fun () ->
    match Atomic.get known with
    | Some known -> known
    | None -> (
      match Ca_certs.authenticator () with
      | Ok one -> Atomic.set known (Some one); one
      | Error (`Msg why) -> failwith ("this machine has no list of the authorities to trust (on Linux it is the package ca-certificates): " ^ why))

let secure ?authenticator t =
  Mirage_crypto_rng_unix.use_default ();
  let authenticator = match authenticator with Some one -> one | None -> trusted () in
  (* TLS would wait for more of it *)
  let handshake = '\x16' and alert = '\x15' in
  t.connection.look <-
    (fun first ->
      let begins = Cstruct.get_char first 0 in
      if begins <> handshake && begins <> alert then fail t "speaks no TLS here: it begins with %S" (Cstruct.to_string first ~len:(min 40 (Cstruct.length first))));
  let config ?ip () = match Paw_tls.Config.client ~ciphers:Tls_ciphers.ours ~authenticator ?ip () with Ok config -> config | Error (`Msg why) -> failwith ("TLS: " ^ why) in
  let begun =
    match (Ipaddr.of_string t.host, Result.bind (Domain_name.of_string t.host) Domain_name.host) with
    | Ok ip, _ -> Paw_tls.Tls_eio.client_of_flow (config ~ip ()) t.flow
    | _, Ok host -> Paw_tls.Tls_eio.client_of_flow (config ()) ~host t.flow
    | _, Error (`Msg why) -> fail t "has no name that a certificate could be for: %s" why
  in
  { t with flow = (begun :> flow) }
