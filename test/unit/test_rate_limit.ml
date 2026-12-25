(* Rate_limit. *)
open Rate_limit

module H = Http

let req_ ?(headers = []) path = H.make_request ~meth:H.GET ~path ~headers ~host:"app.test" ()
let status_ c = (Option.value (Conn.resp c) ~default:(H.text ~status:200 "")).H.status

let%test "within capacity passes; over capacity → 429" =
  let rl = make ~key:(fun _ -> "k") ~capacity:2 ~per_second:0. ~now:(fun () -> 0.) () in
  let one () = status_ (rl (Conn.make (req_ "/x"))) in
  one () = 200 && one () = 200 && one () = 429

let%test "whoever takes another address of the same network for each request counts once" =
  let rl = make ~capacity:2 ~per_second:0. ~now:(fun () -> 0.) () in
  let from ip = status_ (rl (Conn.make (H.make_request ~meth:H.GET ~path:"/x" ~remote_ip:(Some ip) ()))) in
  let first = from "2001:db8:1:2::1" in
  let second = from "2001:db8:1:2::2" in
  let third = from "2001:db8:1:2:ffff::3" in
  let neighbour = from "2001:db8:1:3::1" in
  [ first; second; third; neighbour ] = [ 200; 200; 429; 200 ]

let%test "bucket refills over time" =
  let clock = ref 0. in
  let rl = make ~key:(fun _ -> "k") ~capacity:1 ~per_second:1. ~now:(fun () -> !clock) () in
  let one () = status_ (rl (Conn.make (req_ "/x"))) in
  let a = one () in
  let b = one () in
  clock := 1.0 (* +1s ⇒ +1 token *);
  let d = one () in
  a = 200 && b = 429 && d = 200

let%test "separate keys get separate buckets" =
  let rl = make ~key:(fun c -> Option.get (Conn.req_header c "x-key")) ~capacity:1 ~per_second:0. ~now:(fun () -> 0.) () in
  let one key = status_ (rl (Conn.make (req_ ~headers:[ ("x-key", key) ] "/x"))) in
  one "a" = 200 && one "b" = 200 && one "a" = 429

let%test "nobody gets another bucket by what they say of themselves" =
  let rl = make ~capacity:1 ~per_second:0. ~now:(fun () -> 0.) () in
  let one address = status_ (rl (Conn.make (req_ ~headers:[ ("x-forwarded-for", address) ] "/x"))) in
  one "1.1.1.1" = 200 && one "2.2.2.2" = 429

let%test "what has filled up again is thrown away, and what has not is kept" =
  let buckets = Hashtbl.create 8 in
  List.iter (fun (key, tokens, last) -> Hashtbl.replace buckets key { tokens; last }) [ ("full", 5., 0.); ("filled", 1., 0.); ("in debt", 0., 7.5) ];
  sweep ~capacity:5. ~per_second:0.5 ~now:8. { lock = Mutex.create (); buckets; swept = neg_infinity };
  List.of_seq (Hashtbl.to_seq_keys buckets) = [ "in debt" ]

let%test "domains that count at the same time count right" =
  let rl = make ~key:(fun _ -> "k") ~capacity:1000 ~per_second:0. ~now:(fun () -> 0.) () in
  let some () = List.length (List.filter (fun _ -> status_ (rl (Conn.make (req_ "/x"))) = 200) (List.init 400 Fun.id)) in
  List.fold_left ( + ) 0 (List.map Domain.join (List.init 3 (fun _ -> Domain.spawn some))) = 1000

let%test "a custom ~deny renders the refusal (an API's JSON envelope) and gets the retry-after" =
  let rl =
    make ~key:(fun _ -> "k") ~capacity:1 ~per_second:0.5 ~now:(fun () -> 0.)
      ~deny:(fun ra c -> Conn.json ~status:429 ~headers:[ ("Retry-After", string_of_int ra) ] c (Printf.sprintf {|{"error":"rate limited","status":429,"retry_after":%d}|} ra))
      ()
  in
  let c1 = rl (Conn.make (req_ "/x")) in
  let c2 = rl (Conn.make (req_ "/x")) in
  status_ c1 = 200 && status_ c2 = 429
  && (match Conn.resp c2 with
     | Some r -> List.exists (fun (k, v) -> String.lowercase_ascii k = "retry-after" && v = "2") r.H.headers
     | None -> false)

let%test "eviction is behavior-preserving: a swept full bucket recreates identically" =
  (* a key spends a token, goes fully idle past a sweep, then returns: it must see a fresh full
     bucket — same as a brand-new key — proving the GC changed nothing observable *)
  let clock = ref 0. in
  let rl = make ~key:(fun _ -> "k") ~capacity:1 ~per_second:1. ~now:(fun () -> !clock) () in
  let one () = status_ (rl (Conn.make (req_ "/x"))) in
  let a = one () (* spend the only token *) in
  clock := !clock +. sweep_interval +. 10. (* idle long enough to refill AND trigger a sweep *);
  let b = one () (* fresh full bucket ⇒ allowed *) in
  a = 200 && b = 200
