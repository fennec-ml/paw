(* CSRF protection (Dream.csrf-grade). A per-session secret guards
   state-changing requests. A token embedded in a form is:
     - MASKED with fresh randomness each render (so the value differs every time —
       defeating BREACH-style compression oracles),
     - carries an EXPIRY, and
     - is HMAC-signed with the app secret (so the expiry/payload can't be forged).
   {!verify} returns a distinguishable outcome (Ok / Expired / Wrong_session / Invalid),
   and {!make} rejects unsafe requests whose token isn't [Ok]. Constant-time throughout.
   Requires {!Session.make} earlier in the pipeline. *)

module H = Http

(** Why a CSRF token did or didn't validate. [Expired]/[Wrong_session] happen in normal use
    (a form or session that aged out); [Invalid] means a bad signature or forged payload. *)
type outcome = Ok | Expired | Wrong_session | Invalid

let token_len = 18 (* per-session secret bytes *)
let session_key = "_csrf_secret"
let now () = Unix.gettimeofday ()

(* the app signing secret the {!make} paw stashes on the conn, so {!token} needs no [~secret] at the
   call site (the form-render path reads it from the request) *)
let secret_key : Secret.keys Assigns.key = Assigns.key "paw.csrf"

let xor (a : string) (b : string) : string =
  String.mapi (fun i ch -> Char.chr (Char.code ch lxor Char.code b.[i])) a

(* CSRF stores its per-session secret in the session, so a session paw MUST run first. A
   misordered pipeline would otherwise fail silently (tokens unverifiable, every POST 403) —
   surface it loudly instead. *)
let require_session (c : Conn.t) : unit =
  if not (Session.active c) then
    failwith "Paw.Csrf: no active session — add Session.make earlier in the pipeline"

(* the per-session CSRF secret, creating + storing one if absent (for {!token}) *)
let session_secret (c : Conn.t) : string =
  match Option.bind (Session.get c session_key) Token.of_url with
  | Some raw when String.length raw = token_len -> raw
  | _ ->
    let raw = Token.random token_len in
    ignore (Session.set c session_key (Token.to_url raw));
    raw

(* the per-session CSRF secret WITHOUT creating one (for {!verify}) *)
let session_secret_opt (c : Conn.t) : string option =
  match Option.bind (Session.get c session_key) Token.of_url with
  | Some raw when String.length raw = token_len -> Some raw
  | _ -> None

(* a fresh, embeddable token: masked secret + expiry, signed with the app secret. The secret is read
   from the conn (stashed by the {!make} paw) so a form-render call is just [token conn]; pass
   [~secret] only to override (or in tests without the paw). *)
let token ?secret ?(valid_for = 3600.) (c : Conn.t) : string =
  require_session c;
  let secret =
    match secret with
    | Some s -> s
    | None -> (
        match Conn.get c secret_key with
        | Some keys -> keys.now
        | None -> failwith "Paw.Csrf: no secret on the conn — add Csrf.make to the pipeline")
  in
  let raw = session_secret c in
  let mask = Token.random token_len in
  let masked = Token.to_url (mask ^ xor mask raw) in
  let payload = Printf.sprintf "%s|%.0f" masked (now () +. valid_for) in
  payload ^ "." ^ Token.to_url (Token.mac ~secret payload)

(* [token_opt c] is [Some] a token when the conn can mint one (the Csrf+Session paws ran), else
   [None] — so a form renderer embeds a CSRF field only when CSRF is actually active, without raising. *)
let token_opt ?valid_for (c : Conn.t) : string option =
  match Conn.get c secret_key with
  | None -> None
  | Some _ -> ( try Some (token ?valid_for c) with Failure _ -> None)

(* validate a submitted token against the app [secret] and the session secret *)
let verify ~(secret : string) (c : Conn.t) (tok : string) : outcome =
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

(* The CSRF paw: verify the token on unsafe methods (from the [header] or a body [field]),
   answer 403 unless it is [Ok], decline on [safe] methods. [secret] signs the tokens. *)
let make ?secret ?(field = "_csrf_token") ?(header = "x-csrf-token")
    ?(safe = [ "GET"; "HEAD"; "OPTIONS" ]) () : Pipeline.t =
  (* resolved on first use, as {!Session.make}'s *)
  let key =
    match secret with
    | Some s ->
      if String.length s < Secret.at_least then
        invalid_arg
          (Printf.sprintf "Paw.Csrf.make: ~secret must be at least 16 bytes (got %d) — use a long random string"
             (String.length s));
      fun () -> { Secret.now = s; before = None }
    | None -> Secret.deferred "csrf"
  in
  fun c ->
  require_session c;
  let keys = key () in
  (* stash the secret so a downstream form-render can mint a token with just [Csrf.token conn] *)
  let c = Conn.assign c secret_key keys in
  if List.mem (H.string_of_meth (Conn.meth c)) safe then c
  else
    let submitted =
      match Conn.req_header c header with Some v -> Some v | None -> Conn.body_param c field
    in
    match submitted with
    | Some tok when verify ~secret:keys.now c tok = Ok || Option.fold keys.before ~none:false ~some:(fun secret -> verify ~secret c tok = Ok) -> c
    | _ -> Conn.text ~status:403 c "CSRF token invalid or missing"
