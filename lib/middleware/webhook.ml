(* The signature of a body, by whoever knows the secret. *)

type algo = SHA1 | SHA256

let digits algo ~secret body =
  match algo with SHA1 -> Digestif.SHA1.(to_hex (hmac_string ~key:secret body)) | SHA256 -> Digestif.SHA256.(to_hex (hmac_string ~key:secret body))

let prefix = function SHA1 -> "sha1=" | SHA256 -> "sha256="

let verify ?(algo = SHA256) ~secret ~body signature =
  let signature = String.lowercase_ascii (String.trim signature) and prefix = prefix algo in
  let from = if String.starts_with ~prefix signature then String.length prefix else 0 in
  Token.same (String.sub signature from (String.length signature - from)) (digits algo ~secret body)

let%fixture body = {|{"event":"push","n":1}|}
let%fixture secret = "s3cr3t"
let%fixture sig256 () = digits SHA256 ~secret:secret body
let%test "verify: a correct SHA256 hex passes" = verify ~secret:secret ~body:body (sig256 ())
let%test "verify: GitHub's sha256= prefix is accepted" = verify ~secret:secret ~body:body ("sha256=" ^ (sig256 ()))
let%test "verify: a wrong secret fails" = not (verify ~secret:"nope" ~body:body (sig256 ()))
let%test "verify: a tampered body fails" = not (verify ~secret:secret ~body:{|{"event":"push","n":2}|} (sig256 ()))
let%test "verify: uppercase hex is tolerated" = verify ~secret:secret ~body:body (String.uppercase_ascii (sig256 ()))
let%test "verify: SHA1 with its prefix" = verify ~algo:SHA1 ~secret:secret ~body:body ("sha1=" ^ digits SHA1 ~secret:secret body)
let%test "verify: a garbage signature fails (no crash)" = not (verify ~secret:secret ~body:body "sha256=zzzz")

let sign ?(algo = SHA256) ~secret body = prefix algo ^ digits algo ~secret body
let%test "sign/verify round-trip (the producer/consumer pair)" = verify ~secret:secret ~body:body (sign ~secret:secret body)
let%test "sign emits the prefixed GitHub-style value" = sign ~secret:secret body = "sha256=" ^ (sig256 ())
let%test "sign: SHA1 round-trips with its own prefix" = verify ~algo:SHA1 ~secret:secret ~body:body (sign ~algo:SHA1 ~secret:secret body)

let guard ?(header = "x-hub-signature-256") ?algo ~secret () : Pipeline.t =
 fun c ->
  match Conn.req_header c header with
  | Some signature when verify ?algo ~secret ~body:(Conn.req c).body signature -> c
  | _ -> Conn.text ~status:401 c "Invalid signature"

let%fixture conn ?sig_ () = Conn.make (Http.make_request ~meth:Http.POST ~path:"/hook" ~headers:(match sig_ with Some s -> [ ("x-hub-signature-256", s) ] | None -> []) ~body:body ())
let%fixture status c = match Conn.resp c with Some r -> r.Http.status | None -> 0
let%fixture declined c = Conn.resp c = None
let%test "guard: a valid signature passes" = declined (guard ~secret:secret () (conn ~sig_:("sha256=" ^ (sig256 ())) ()))
let%test "guard: a missing signature is 401" = status (guard ~secret:secret () (conn ())) = 401
let%test "guard: a bad signature is 401" = status (guard ~secret:secret () (conn ~sig_:"sha256=deadbeef" ())) = 401
