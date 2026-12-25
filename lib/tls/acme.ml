(* Automatic HTTPS: what an app says about it, and how a certificate is ordered then. What becomes of the certificates is in
   {!Certificates}, and what is said on the wire in {!Acme_client}. *)

let letsencrypt_prod = "https://acme-v02.api.letsencrypt.org/directory"
let letsencrypt_staging = "https://acme-staging-v02.api.letsencrypt.org/directory"

type dns_provider = { upsert_txt : name:string -> value:string -> unit; remove_txt : name:string -> unit }

type config = {
  email : string option;
  store : Cert_store.t;
  directory : (string, string) result; (* or why the environment cannot be understood, which is told when a server begins *)
  domains : string list option;
  dns_provider : dns_provider option;
  on_demand : (string -> bool) option;
}

let usual_folder () =
  let below state = Filename.concat state (Filename.concat (Setting.owner ()) "acme") in
  match (Setting.get "ACME_DIR", Sys.getenv_opt "XDG_STATE_HOME", Sys.getenv_opt "HOME") with
  | Some dir, _, _ -> dir
  | None, Some state, _ -> below state
  | None, None, home -> below (Filename.concat (Option.value home ~default:".") ".local/state")

let auto ?email ?store ?staging ?domains ?directory ?dns_provider ?on_demand () =
  let which set =
    match (set, directory, staging) with
    | Some true, _, _ | None, None, Some true -> letsencrypt_staging
    | _, Some url, _ -> url
    | _, None, _ -> letsencrypt_prod
  in
  let directory = Result.map which (Setting.switch "ACME_STAGING") in
  let email = match Setting.get "ACME_EMAIL" with None -> email | set -> set in
  { email; store = (match store with Some store -> store | None -> Cert_store.file ~dir:(usual_folder ())); directory; domains; dns_provider; on_demand }

let domains config = config.domains
let any_name config = Option.is_some config.on_demand
let wildcards config = Option.is_some config.dns_provider

(* What any other authority gave is kept apart, above all by the one for trying out: nobody trusts its certificates, and they would be
   taken for good ones until they end. *)
let apart ~directory (store : Cert_store.t) =
  let own key = match String.split_on_char '/' directory with _ :: _ :: host :: _ when directory <> letsencrypt_prod -> host ^ "/" ^ key | _ -> key in
  { Cert_store.get = (fun key -> store.get (own key)); put = (fun key -> store.put (own key)); delete = (fun key -> store.delete (own key)); with_lease = (fun key -> store.with_lease (own key)) }

(* one account for all that share the store, whichever of them comes first *)
let rec account (store : Cert_store.t) ~wait =
  match store.get "account.pem" with
  | Some pem -> (
    match X509.Private_key.decode_pem pem with
    | Ok key -> key
    | Error (`Msg why) -> failwith (Printf.sprintf "account.pem in the store is no private key (%s). Without that file a new account is made" why))
  | None ->
    let make () = if store.get "account.pem" = None then store.put "account.pem" (X509.Private_key.encode_pem (X509.Private_key.generate ~bits:2048 `RSA)) in
    if not (store.with_lease "account" make) then wait ();
    account store ~wait

(* longer than all that may take a while by itself, so this is for what the app does with its DNS or its store *)
let long = 600.

(* before the authority looks for a record: what a provider has taken is mostly not to be seen everywhere at once *)
let spreading = 10.

let certificates config ~net ~clock ~tell names =
  let make directory =
    let store = apart ~directory config.store in
    let publish provider ~name ~value = provider.upsert_txt ~name ~value; Eio.Time.sleep clock spreading; fun () -> provider.remove_txt ~name in
    let dns = Option.map publish config.dns_provider in
    let order ~show name =
      match Eio.Time.with_timeout_exn clock long (fun () -> Acme_client.obtain ~net ~clock ?dns ~directory ~account_key:(account store ~wait:(fun () -> Eio.Time.sleep clock 1.)) ?email:config.email ~show name) with
      | result -> result
      | exception Eio.Time.Timeout -> Error (Acme_client.failure (Failure "it was not done within ten minutes"))
    in
    Mirage_crypto_rng_unix.use_default ();
    Certificates.make ~now:(fun () -> Eio.Time.now clock) ~sleep:(Eio.Time.sleep clock) ~tell ~store ~order ?on_demand:config.on_demand names
  in
  Result.map make config.directory
