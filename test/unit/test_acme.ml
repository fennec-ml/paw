(* Acme. *)
open Acme

let%test "the environment has the last word, and what cannot be understood is told" =
  let store = Cert_store.memory () in
  let with_ ?directory ~email ~staging f =
    Support.with_env [ ("PAW_ACME_EMAIL", email); ("PAW_ACME_STAGING", staging) ] (fun () -> f (auto ~email:"app@a.test" ~store ~staging:true ?directory ()))
  in
  with_ ~email:"" ~staging:"" (fun c -> (c.email, c.directory) = (Some "app@a.test", Ok letsencrypt_staging))
  && with_ ~email:"ops@a.test" ~staging:"0" (fun c -> (c.email, c.directory) = (Some "ops@a.test", Ok letsencrypt_prod))
  && with_ ~email:"" ~staging:"ture" (fun c -> c.directory = Error {|PAW_ACME_STAGING is "ture", and it can be 1 or 0|})
  && List.for_all (fun (staging, directory) -> with_ ~directory:"https://ca.a.test/dir" ~email:"" ~staging (fun c -> c.directory = directory))
       [ ("", Ok "https://ca.a.test/dir"); ("0", Ok "https://ca.a.test/dir"); ("1", Ok letsencrypt_staging); ("ture", Error {|PAW_ACME_STAGING is "ture", and it can be 1 or 0|}) ]

let%test "what the authority for trying out gave is not taken for a certificate that others trust" =
  let store = Cert_store.memory () in
  let trying = apart ~directory:letsencrypt_staging store and real = apart ~directory:letsencrypt_prod store in
  trying.put "a.test.pem" "tried";
  real.get "a.test.pem" = None && trying.get "a.test.pem" = Some "tried"
  && (real.put "a.test.pem" "real"; store.get "a.test.pem" = Some "real" && trying.get "a.test.pem" = Some "tried")

let%test "an account that cannot be read is told, and not replaced by another one" =
  let store = Cert_store.memory () in
  store.put "account.pem" "half of a k";
  match account store ~wait:ignore with
  | _ -> false
  | exception Failure why -> Hunt_unit.contains why "account.pem in the store is no private key"
