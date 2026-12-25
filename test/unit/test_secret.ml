(* Secret. *)
open Secret

let%test "a set secret is used; a short one is refused" =
  resolve ~value:(Some "0123456789abcdef") ~dev:false ~mint:(fun () -> assert false) = "0123456789abcdef"
  && (try ignore (resolve ~value:(Some "short") ~dev:true ~mint:ephemeral); false with Invalid_argument _ -> true)

let%test "dev without one mints; production without one refuses, naming the variable" =
  resolve ~value:None ~dev:true ~mint:(fun () -> "minted-secret-xyz") = "minted-secret-xyz"
  && (try ignore (resolve ~value:None ~dev:false ~mint:ephemeral); false
      with Invalid_argument m -> Hunt_unit.contains m "PAW_SECRET is required in production")

let%test "derived keys are per purpose, stable, and never the base" =
  let s = derive "session" and c = derive "csrf" in
  s <> c && s = derive "session" && s <> base () && String.length s = 32

(* module-load time is before the test runner declares dev — a production context with no secret,
   where [derive] raises. Building must not; first use (or the server's [check]) must. *)
let%test "a deferred key resolves on first use — building one, at module load, never does" =
  let calls = ref 0 in
  let no_secret _ = incr calls; invalid_arg "PAW_SECRET is required in production" in
  let k = deferred_with ~derive:no_secret "deferred-test" in
  let built_quietly = !calls = 0 in
  let check_raises = (try check (); false with Invalid_argument _ -> true) in
  (* drop the throwing cell so later [check]s (the server's) see only real keys *)
  Atomic.set deferred_cells (List.filter (fun g -> g != k) (Atomic.get deferred_cells));
  let real = deferred "deferred-real" in
  built_quietly && check_raises && real () = derive "deferred-real" && real () == real ()
