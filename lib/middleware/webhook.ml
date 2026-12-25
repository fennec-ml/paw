(* The signature of a body, by whoever knows the secret. *)

type algo = SHA1 | SHA256

let digits algo ~secret body =
  match algo with SHA1 -> Digestif.SHA1.(to_hex (hmac_string ~key:secret body)) | SHA256 -> Digestif.SHA256.(to_hex (hmac_string ~key:secret body))

let prefix = function SHA1 -> "sha1=" | SHA256 -> "sha256="

let verify ?(algo = SHA256) ~secret ~body signature =
  let signature = String.lowercase_ascii (String.trim signature) and prefix = prefix algo in
  let from = if String.starts_with ~prefix signature then String.length prefix else 0 in
  Token.same (String.sub signature from (String.length signature - from)) (digits algo ~secret body)

let sign ?(algo = SHA256) ~secret body = prefix algo ^ digits algo ~secret body

let guard ?(header = "x-hub-signature-256") ?algo ~secret () : Pipeline.t =
 fun c ->
  match Conn.req_header c header with
  | Some signature when verify ?algo ~secret ~body:(Conn.req c).body signature -> c
  | _ -> Conn.text ~status:401 c "Invalid signature"
