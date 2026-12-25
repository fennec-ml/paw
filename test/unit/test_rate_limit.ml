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
  let rl = make ~capacity:1 ~per_second:0. ~now:(fun () -> 0.) () in
  let one k = status_ (rl (Conn.make (req_ ~headers:[ ("x-forwarded-for", k) ] "/x"))) in
  one "1.1.1.1" = 200 && one "2.2.2.2" = 200 && one "1.1.1.1" = 429

let%test "sweep_dead evicts fully-recovered buckets, keeps in-debt ones (bounds the table)" =
  let cap = 5.0 in
  let table : (string, bucket) Hashtbl.t = Hashtbl.create 8 in
  Hashtbl.replace table "full" { tokens = cap; last = 0. };
  Hashtbl.replace table "recovered" { tokens = 1.; last = 0. } (* +4 over 8s @0.5/s ⇒ full *);
  Hashtbl.replace table "in_debt" { tokens = 0.; last = 7.5 } (* +0.25 over 0.5s ⇒ still in debt *);
  sweep_dead ~cap ~per_second:0.5 ~now:8.0 table;
  (not (Hashtbl.mem table "full"))
  && (not (Hashtbl.mem table "recovered"))
  && Hashtbl.mem table "in_debt"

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
