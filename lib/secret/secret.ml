(* The app's one signing secret, with no silent fallback where it matters: a random one in production would mean that every deploy logs
   everybody out and every replica rejects the others' cookies, which shows far from its cause.

   Paws use what is derived of it for their purpose, so the key of the sessions and that of the CSRF tokens are distinct, and one that
   leaks says nothing about the others. *)

let at_least = 16

let resolve name ~value ~is_dev ~mint =
  match value with
  | Some secret when String.length secret >= at_least -> secret
  | Some _ -> invalid_arg (Printf.sprintf "%s must have at least %d bytes" name at_least)
  | None when is_dev -> mint ()
  | None ->
    invalid_arg
      (Printf.sprintf
         "%s is required in production (at least %d bytes, the same on every replica; e.g. `openssl rand \
          -base64 32`). Without it every deploy would log all users out."
         name at_least)

let base = Memo.make (fun () -> resolve (Setting.name "SECRET") ~value:(Setting.get "SECRET") ~is_dev:(Setting.is_dev ()) ~mint:Token.fresh)

let base_before =
  Memo.make (fun () ->
      match Setting.get "SECRET_BEFORE" with
      | None -> None
      | value -> Some (resolve (Setting.name "SECRET_BEFORE") ~value ~is_dev:false ~mint:Token.fresh))

let derived purpose secret = Token.mac ~secret (Setting.owner () ^ "\000" ^ purpose)
let derive purpose = derived purpose (base ())

type keys = { now : string; before : string option }

(* A paw that stands at the top of an app's file must not ask for the secret right there: a test links that file, too, and has none.
   So it asks when the first request comes, and the server asks for all of them before it lets anybody in. *)
let wanted : (unit -> keys) list Atomic.t = Atomic.make []

let deferred purpose =
  let keys = Memo.make (fun () -> { now = derive purpose; before = Option.map (derived purpose) (base_before ()) }) in
  let rec want () =
    let others = Atomic.get wanted in
    if not (Atomic.compare_and_set wanted others (keys :: others)) then want ()
  in
  want ();
  keys

let check () = List.iter (fun keys -> ignore (keys ())) (Atomic.get wanted)
