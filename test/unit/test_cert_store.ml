(* Cert_store. *)
open Cert_store

let in_a_new_folder_ test =
  let top = Filename.temp_dir "paw-store" "" in
  let rec remove path =
    if Sys.is_directory path then (Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path); Sys.rmdir path) else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove top) (fun () -> test (Filename.concat top "of/a/new/machine"))

let%test_unit "each kind keeps what it is given, and gives a lease to one at a time" =
  let same what store =
    Hunt_unit.check (what ^ ": nothing at first") (store.get "a/key" = None);
    store.put "a/key" "one";
    store.put "a/key" "two";
    Hunt_unit.check (what ^ ": the last one") (store.get "a/key" = Some "two" && store.get "another" = None);
    let inner = ref true and other = ref false in
    let outer = store.with_lease "a/key" (fun () -> inner := store.with_lease "a/key" ignore; other := store.with_lease "another" ignore) in
    Hunt_unit.check (what ^ ": one lease of a key") (outer && (not !inner) && !other && store.with_lease "a/key" ignore);
    store.delete "a/key";
    store.delete "a/key";
    Hunt_unit.check (what ^ ": gone") (store.get "a/key" = None)
  in
  same "memory" (memory ());
  in_a_new_folder_ (fun dir -> same "file" (file ~dir))

let%test_unit "the folder is made with those above it when something is to be kept, and all of it is for its owner alone" =
  in_a_new_folder_ @@ fun dir ->
  let store = file ~dir and rights path = (Unix.stat path).st_perm in
  Hunt_unit.check "not before" (store.get "account.pem" = None && not (Sys.file_exists dir));
  store.put "account.pem" "secret";
  Hunt_unit.check "nobody else can read it" (rights dir = 0o700 && rights (Filename.dirname dir) = 0o700 && rights (Filename.concat dir "account.pem") = 0o600);
  Hunt_unit.check "nothing is left of how it was written" (Sys.readdir dir = [| "account.pem" |])
