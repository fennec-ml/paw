(** Verifies the signature of a webhook: whether what another service sends here is from that service. It has a secret in common with the
    app, and signs the body with it (HMAC), as GitHub, Shopify and Slack do.

    {[ Paw.endpoint () |> Paw.post "/hooks/github" (Paw.seq [ Webhook.guard ~secret (); create ]) ]} *)

type algo = SHA1 | SHA256

(** Answers with a 401 unless the signature in [header] is that of the body. Without it that is [x-hub-signature-256], as GitHub has it. *)
val guard : ?header:string -> ?algo:algo -> secret:string -> unit -> Pipeline.t

(** For a service that sends it in another way. The signature is in hexadecimal digits, with or without [sha256=] before them. How long this
    takes says nothing about the right one. *)
val verify : ?algo:algo -> secret:string -> body:string -> string -> bool

(** For a webhook of your own: the value of the header that goes with this body, ["sha256=…"].

    {[
      let headers = [ ("X-Signature", Webhook.sign ~secret body) ] in
      Client.request ~net ~public:true ~meth:"POST" ~headers ~body "https://customer.example.com/orders"
    ]} *)
val sign : ?algo:algo -> secret:string -> string -> string
