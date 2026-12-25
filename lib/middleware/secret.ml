(* The app's one signing secret, with no silent fallback where it matters: a random one in production would mean that every deploy logs
   everybody out and every replica rejects the others' cookies, which shows far from its cause.

   Paws use [derive purpose], an HMAC of it, so the key of the sessions and that of the CSRF tokens are distinct, and one that leaks
   says nothing about the others. *)

let min_bytes = 16

let ephemeral () =
  let ic = open_in_bin "/dev/urandom" in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> Base64.encode_string (really_input_string ic 24))

(* pure, for tests: the variable's value (if any), whether we are in dev, and an ephemeral minter *)
let resolve ~value ~dev ~mint =
  match value with
  | Some s when String.length s >= min_bytes -> s
  | Some _ -> invalid_arg (Printf.sprintf "%s must be at least %d bytes" (Setting.name "SECRET") min_bytes)
  | None when dev -> mint ()
  | None ->
    invalid_arg
      (Printf.sprintf
         "%s is required in production (at least %d bytes, the same on every replica; e.g. `openssl rand \
          -base64 32`). Without it every deploy would log all users out."
         (Setting.name "SECRET") min_bytes)

let base =
  let memo = lazy (resolve ~value:(Setting.get "SECRET") ~dev:(Setting.is_dev ()) ~mint:ephemeral) in
  fun () -> Lazy.force memo

let derive purpose = Digestif.SHA256.(to_raw_string (hmac_string ~key:(base ()) (Setting.owner () ^ "\000" ^ purpose)))

(* A paw built at module load (a [let] at the top of an app's file) must not resolve the secret
   THEN: a native test runner links that module and is not dev, so it would demand a production
   secret to run a unit test. [deferred] resolves on first use instead; [check] — called by the
   server before it binds — resolves every one, so a missing production secret still fails the boot,
   never a request. The cell is an atomic, not a [Lazy]: forcing one lazy from two domains raises. *)
let deferred_cells : (unit -> string) list Atomic.t = Atomic.make []

let deferred_with ~derive purpose =
  let cell = Atomic.make None in
  let get () =
    match Atomic.get cell with
    | Some k -> k
    | None -> let k = derive purpose in Atomic.set cell (Some k); k (* deterministic: a race derives the same key *)
  in
  let rec register () = let l = Atomic.get deferred_cells in if not (Atomic.compare_and_set deferred_cells l (get :: l)) then register () in
  register ();
  get

let deferred purpose = deferred_with ~derive purpose

let check () = List.iter (fun get -> ignore (get ())) (Atomic.get deferred_cells)
