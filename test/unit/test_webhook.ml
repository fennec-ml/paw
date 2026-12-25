(* Webhook. *)
open Webhook

module H = Http

let body_ = {|{"event":"push","n":1}|}
let secret_ = "s3cr3t"
let sig256_ = hmac_hex SHA256 ~secret:secret_ body_

let%test "verify: a correct SHA256 hex passes" = verify ~secret:secret_ ~body:body_ sig256_
let%test "verify: GitHub's sha256= prefix is accepted" = verify ~secret:secret_ ~body:body_ ("sha256=" ^ sig256_)
let%test "verify: a wrong secret fails" = not (verify ~secret:"nope" ~body:body_ sig256_)
let%test "verify: a tampered body fails" = not (verify ~secret:secret_ ~body:{|{"event":"push","n":2}|} sig256_)
let%test "verify: uppercase hex is tolerated" = verify ~secret:secret_ ~body:body_ (String.uppercase_ascii sig256_)
let%test "verify: SHA1 with its prefix" = verify ~algo:SHA1 ~secret:secret_ ~body:body_ ("sha1=" ^ hmac_hex SHA1 ~secret:secret_ body_)
let%test "verify: a garbage signature fails (no crash)" = not (verify ~secret:secret_ ~body:body_ "sha256=zzzz")

let%test "sign/verify round-trip (the producer/consumer pair)" = verify ~secret:secret_ ~body:body_ (sign ~secret:secret_ body_)
let%test "sign emits the prefixed GitHub-style value" = sign ~secret:secret_ body_ = "sha256=" ^ sig256_
let%test "sign: SHA1 round-trips with its own prefix" = verify ~algo:SHA1 ~secret:secret_ ~body:body_ (sign ~algo:SHA1 ~secret:secret_ body_)

let conn_ ?sig_ () = Conn.make (H.make_request ~meth:H.POST ~path:"/hook" ~headers:(match sig_ with Some s -> [ ("x-hub-signature-256", s) ] | None -> []) ~body:body_ ())
let status_ c = match Conn.resp c with Some r -> r.H.status | None -> 0
let declined c = Conn.resp c = None

let%test "guard: a valid signature passes" = declined (guard ~secret:secret_ () (conn_ ~sig_:("sha256=" ^ sig256_) ()))
let%test "guard: a missing signature is 401" = status_ (guard ~secret:secret_ () (conn_ ())) = 401
let%test "guard: a bad signature is 401" = status_ (guard ~secret:secret_ () (conn_ ~sig_:"sha256=deadbeef" ())) = 401
