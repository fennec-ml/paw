(** HTTPS with certificates that you have, for [~tls] of {!Paw.serve}.

    {[ let () = Paw.serve ~tls:(Tls_termination.of_files ~cert:"fullchain.pem" ~key:"privkey.pem") [ web ] ]}

    All of these raise [Failure], with a sentence, for what is no certificate or does not fit its key. *)

type t

(** From two files in PEM. A key on a curve, such as [openssl ecparam -name prime256v1 -genkey] makes, costs the server much less for each new
    connection than one of RSA, and every client of today knows it. *)
val of_files : cert:string -> key:string -> t

(** From the texts themselves. *)
val of_pem : cert:string -> key:string -> t

(** Several, each a certificate and its key. A visitor gets the one for the name that is asked for, or the first one. *)
val of_file_pairs : (string * string) list -> t

(** One that nobody trusts, for this process alone: what [PAW_DEV_TLS=on] uses to try out in development what only happens with HTTPS.
    @param hosts [["localhost"]] without it *)
val self_signed : ?hosts:string list -> unit -> t

(** {1 Step by step} *)

(** A certificate with those that vouch for it, and its key. *)
type chain = X509.Certificate.t list * X509.Private_key.t

(** From texts in PEM. *)
val chain_of_pem : cert:string -> key:string -> chain

(** {!of_file_pairs} for chains that are there already. *)
val server_of_chains : chain list -> t

(**/**)

(* for what speaks TLS here *)
val config : t -> Paw_tls.Config.server
