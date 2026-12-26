(* A token is the secret of the session under a mask that is new each time, and the time until which it is good, both signed. *)

type outcome = Ok | Expired | Wrong_session | Invalid

let token_len = 18
let session_key = "_csrf_secret"
let now () = Unix.gettimeofday ()

(* what [make] signs with, for [token] *)
let secret_key : Secret.keys Assigns.key = Assigns.key "paw.csrf"

let xor a b = String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code b.[i])) a

(* without a session no token would ever be right, and nobody would see why *)
let require_session c = if not (Session.active c) then failwith "Paw.Csrf: there is no session here, Session.make has to come before"

let session_secret_opt c =
  match Option.bind (Session.get c session_key) Token.of_url with Some raw when String.length raw = token_len -> Some raw | _ -> None

let session_secret c =
  match session_secret_opt c with
  | Some raw -> raw
  | None ->
    let raw = Token.random token_len in
    ignore (Session.set c session_key (Token.to_url raw));
    raw

let token ?secret ?(valid_for = 3600.) c =
  require_session c;
  let secret =
    match secret with
    | Some s -> s
    | None -> (
        match Conn.get c secret_key with
        | Some keys -> keys.now
        | None -> failwith "Paw.Csrf: Csrf.make has not been here, and there is no other secret")
  in
  let raw = session_secret c in
  let mask = Token.random token_len in
  let masked = Token.to_url (mask ^ xor mask raw) in
  let payload = Printf.sprintf "%s|%.0f" masked (now () +. valid_for) in
  payload ^ "." ^ Token.to_url (Token.mac ~secret payload)

let%fixture req ?(meth = Http.GET) ?(headers = []) ?(body = "") path =
  Http.make_request ~meth ~path ~headers ~body ()

let%fixture app_secret = "app-signing-secret"
let%fixture sess_secret = "session-signing-secret"
let%fixture with_session () = Session.make ~secret:sess_secret () (Conn.make (req "/"))

let%test "tokens non-empty" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  t1 <> ""

let%test "each render masks differently" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  let t2 = token ~secret:app_secret c in
  t1 <> t2

let%test "token raises without session" =
  let no_sess () = Conn.make (req "/") in
  (try ignore (token ~secret:app_secret (no_sess ())); false with Failure _ -> true)

let token_opt ?valid_for c = if Conn.get c secret_key <> None && Session.active c then Some (token ?valid_for c) else None

let verify ~secret c tok =
  match String.rindex_opt tok '.' with
  | None -> Invalid
  | Some i ->
    let payload = String.sub tok 0 i and sig_ = String.sub tok (i + 1) (String.length tok - i - 1) in
    if not (Token.same sig_ (Token.to_url (Token.mac ~secret payload))) then Invalid
    else (
      match String.index_opt payload '|' with
      | None -> Invalid
      | Some j -> (
        let masked_b64 = String.sub payload 0 j in
        let exp_str = String.sub payload (j + 1) (String.length payload - j - 1) in
        match float_of_string_opt exp_str with
        | None -> Invalid
        | Some exp when now () > exp -> Expired
        | Some _ -> (
          match (Token.of_url masked_b64, session_secret_opt c) with
          | Some s, Some raw when String.length s = 2 * token_len ->
            let mask = String.sub s 0 token_len and m = String.sub s token_len token_len in
            if Token.same (xor mask m) raw then Ok else Wrong_session
          | _, None -> Wrong_session
          | _ -> Invalid)))

let%test "fresh token is Ok" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  verify ~secret:app_secret c t1 = Ok

let%test "other masked token also Ok" =
  let c = with_session () in
  let _t1 = token ~secret:app_secret c in
  let t2 = token ~secret:app_secret c in
  verify ~secret:app_secret c t2 = Ok

let%test "wrong app secret -> Invalid" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  verify ~secret:"other" c t1 = Invalid

let%test "tampered token -> Invalid" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  verify ~secret:app_secret c (t1 ^ "AA") = Invalid

let%test "garbage -> Invalid" =
  let c = with_session () in
  verify ~secret:app_secret c "no-dot" = Invalid

let%test "other session -> Wrong_session" =
  let c = with_session () in
  let t1 = token ~secret:app_secret c in
  let other = with_session () in
  verify ~secret:app_secret other t1 = Wrong_session

let%test "past-expiry -> Expired" =
  let c = with_session () in
  let expired = token ~secret:app_secret ~valid_for:(-1.0) c in
  verify ~secret:app_secret c expired = Expired

let make ?secret ?(field = "_csrf_token") ?(header = "x-csrf-token") ?(safe = [ "GET"; "HEAD"; "OPTIONS" ])
    ?(deny = fun c -> Conn.text ~status:403 c "CSRF token invalid or missing") () : Pipeline.t =
  let key =
    match secret with
    | Some s ->
      if String.length s < Secret.at_least then
        invalid_arg
          (Printf.sprintf "Paw.Csrf.make: a secret has at least 16 bytes, and this one has %d"
             (String.length s));
      fun () -> { Secret.now = s; before = None }
    | None -> Secret.deferred "csrf"
  in
  fun c ->
  require_session c;
  let keys = key () in
  let c = Conn.assign c secret_key keys in
  if List.mem (Http.string_of_meth (Conn.meth c)) safe then c
  else
    let submitted =
      match Conn.req_header c header with Some v -> Some v | None -> Conn.body_param c field
    in
    match submitted with
    | Some tok when verify ~secret:keys.now c tok = Ok || Option.fold keys.before ~none:false ~some:(fun secret -> verify ~secret c tok = Ok) -> c
    | _ -> deny c

let%test "weak secret rejected" =
  (match (try Some (make ~secret:"short" ()) with Invalid_argument _ -> None) with Some _ -> false | None -> true)

let%test "make raises without session" =
  let no_sess () = Conn.make (req "/") in
  (try ignore (make ~secret:app_secret () (no_sess ())); false with Failure _ -> true)

let%test_unit "GET is not gated" =
  let g = with_session () in
  let _tok = token ~secret:app_secret g in
  let g = Conn.text g "form" in
  let cookie =
    match
      Headers.get_all
        (Conn.apply_before_send g (Option.value (Conn.resp g) ~default:(Http.text ""))).Http.headers
        "set-cookie"
    with
    | s :: _ -> ( match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s)
    | [] -> ""
  in
  let mk ?(meth = Http.GET) ?(headers = []) ?(body = "") () =
    Session.make ~secret:sess_secret () (Conn.make (req ~meth ~headers:(("Cookie", cookie) :: headers) ~body "/"))
  in
  let csrf = make ~secret:app_secret () in
  Hunt_unit.check "GET not gated" (not (Conn.answered (csrf (mk ~meth:Http.GET ()))))

let%test_unit "POST with valid header passes" =
  let g = with_session () in
  let tok = token ~secret:app_secret g in
  let g = Conn.text g "form" in
  let cookie =
    match
      Headers.get_all
        (Conn.apply_before_send g (Option.value (Conn.resp g) ~default:(Http.text ""))).Http.headers
        "set-cookie"
    with
    | s :: _ -> ( match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s)
    | [] -> ""
  in
  let mk ?(meth = Http.POST) ?(headers = []) ?(body = "") () =
    Session.make ~secret:sess_secret () (Conn.make (req ~meth ~headers:(("Cookie", cookie) :: headers) ~body "/"))
  in
  let csrf = make ~secret:app_secret () in
  Hunt_unit.check "POST header passes" (not (Conn.answered (csrf (mk ~headers:[ ("x-csrf-token", tok) ] ()))))

let%test_unit "POST with valid body token passes" =
  let g = with_session () in
  let tok = token ~secret:app_secret g in
  let g = Conn.text g "form" in
  let cookie =
    match
      Headers.get_all
        (Conn.apply_before_send g (Option.value (Conn.resp g) ~default:(Http.text ""))).Http.headers
        "set-cookie"
    with
    | s :: _ -> ( match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s)
    | [] -> ""
  in
  let mk ?(meth = Http.POST) ?(headers = []) ?(body = "") () =
    Session.make ~secret:sess_secret () (Conn.make (req ~meth ~headers:(("Cookie", cookie) :: headers) ~body "/"))
  in
  let csrf = make ~secret:app_secret () in
  let body = "_csrf_token=" ^ tok in
  Hunt_unit.check "POST body passes"
    (not (Conn.answered (csrf (mk ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body ()))))

let%test_unit "POST with no token -> 403" =
  let g = with_session () in
  let _tok = token ~secret:app_secret g in
  let g = Conn.text g "form" in
  let cookie =
    match
      Headers.get_all
        (Conn.apply_before_send g (Option.value (Conn.resp g) ~default:(Http.text ""))).Http.headers
        "set-cookie"
    with
    | s :: _ -> ( match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s)
    | [] -> ""
  in
  let mk ?(meth = Http.POST) ?(headers = []) ?(body = "") () =
    Session.make ~secret:sess_secret () (Conn.make (req ~meth ~headers:(("Cookie", cookie) :: headers) ~body "/"))
  in
  let csrf = make ~secret:app_secret () in
  Hunt_unit.check "no token -> 403"
    ((match Conn.resp (csrf (mk ())) with Some r -> r.Http.status | None -> 0) = 403)

let%test "another answer to it can be given" =
  let conn = Session.make ~secret:sess_secret () (Conn.make (req ~meth:Http.POST "/")) in
  match Conn.resp (make ~secret:app_secret ~deny:(fun c -> Conn.text ~status:403 c "load the page again") () conn) with Some r -> r.Http.body = "load the page again" | None -> false

let%test_unit "POST with bad token -> 403" =
  let g = with_session () in
  let _tok = token ~secret:app_secret g in
  let g = Conn.text g "form" in
  let cookie =
    match
      Headers.get_all
        (Conn.apply_before_send g (Option.value (Conn.resp g) ~default:(Http.text ""))).Http.headers
        "set-cookie"
    with
    | s :: _ -> ( match String.index_opt s ';' with Some i -> String.sub s 0 i | None -> s)
    | [] -> ""
  in
  let mk ?(meth = Http.POST) ?(headers = []) ?(body = "") () =
    Session.make ~secret:sess_secret () (Conn.make (req ~meth ~headers:(("Cookie", cookie) :: headers) ~body "/"))
  in
  let csrf = make ~secret:app_secret () in
  Hunt_unit.check "bad token -> 403"
    ((match Conn.resp (csrf (mk ~headers:[ ("x-csrf-token", "wrong") ] ())) with Some r -> r.Http.status | None -> 0) = 403)
