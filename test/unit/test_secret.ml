(* Secret. *)
open Secret

let resolve_ = resolve "PAW_SECRET"
let is_refused_ f = match f () with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why "PAW_SECRET"

let%test "one that is given is used, and a short one is refused" =
  resolve_ ~value:(Some "0123456789abcdef") ~is_dev:false ~mint:(fun () -> assert false) = "0123456789abcdef"
  && is_refused_ (fun () -> resolve_ ~value:(Some "short") ~is_dev:true ~mint:Token.fresh)

let%test "without one development makes one up, and production does not begin" =
  resolve_ ~value:None ~is_dev:true ~mint:(fun () -> "minted") = "minted" && is_refused_ (fun () -> resolve_ ~value:None ~is_dev:false ~mint:Token.fresh)

let%test "each purpose has a key of its own, which stays the same and is not the secret" =
  let sessions = derive "session" in
  sessions <> derive "csrf" && sessions = derive "session" && sessions <> base () && String.length sessions = 32

let%test "a key is not asked for before it is needed, or the server begins" =
  let keys = deferred "a test" in
  List.memq keys (Atomic.get wanted) && (keys ()).now = derive "a test" && keys () == keys ()
