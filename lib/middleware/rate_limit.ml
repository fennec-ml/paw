(* Each client has a bucket of tokens, which fills up as time goes on, and each request takes one. *)

type bucket = { mutable tokens : float; mutable last : float }

(* The buckets lie in several tables, each with a lock of its own, so that the cores seldom wait for each other. *)
type table = { lock : Mutex.t; buckets : (string, bucket) Hashtbl.t; mutable swept : float }

let tables = 64

(* A server without a proxy that listens at a file knows no address, and all are one then. What a client says of itself counts for nothing. *)
let by_address c = match Conn.remote_ip c with Some ip -> Ip.counts_as ip | None -> ""

let refilled ~capacity ~per_second ~now bucket = Float.min capacity (bucket.tokens +. (Float.max 0. (now -. bucket.last) *. per_second))

(* A full bucket is as good as none, so those are thrown away now and then: there could be one for every address in the world. *)
let sweep_interval = 60.

let sweep ~capacity ~per_second ~now table =
  if per_second > 0. && now -. table.swept >= sweep_interval then begin
    table.swept <- now;
    Hashtbl.filter_map_inplace (fun _ bucket -> if refilled ~capacity ~per_second ~now bucket >= capacity then None else Some bucket) table.buckets
  end

let%test "what has filled up again is thrown away, and what has not is kept" =
  let buckets = Hashtbl.create 8 in
  List.iter (fun (key, tokens, last) -> Hashtbl.replace buckets key { tokens; last }) [ ("full", 5., 0.); ("filled", 1., 0.); ("in debt", 0., 7.5) ];
  sweep ~capacity:5. ~per_second:0.5 ~now:8. { lock = Mutex.create (); buckets; swept = neg_infinity };
  List.of_seq (Hashtbl.to_seq_keys buckets) = [ "in debt" ]

let refuse seconds c = Conn.text ~status:429 ~headers:[ ("Retry-After", string_of_int seconds) ] c "Too Many Requests"

let make ?(key = by_address) ?(capacity = 100) ?(per_second = 10.) ?(now = Unix.gettimeofday) ?(deny = refuse) () : Pipeline.t =
  let all = Array.init tables (fun _ -> { lock = Mutex.create (); buckets = Hashtbl.create 16; swept = neg_infinity }) in
  let capacity = float_of_int capacity in
  (* [None] if there was a token, or else in how many seconds there is one *)
  let take key =
    let table = all.(Hashtbl.hash key mod tables) and now = now () in
    Mutex.protect table.lock @@ fun () ->
    sweep ~capacity ~per_second ~now table;
    let bucket =
      match Hashtbl.find_opt table.buckets key with
      | Some bucket -> bucket
      | None ->
        let bucket = { tokens = capacity; last = now } in
        Hashtbl.replace table.buckets key bucket;
        bucket
    in
    bucket.tokens <- refilled ~capacity ~per_second ~now bucket;
    bucket.last <- now;
    if bucket.tokens >= 1. then (bucket.tokens <- bucket.tokens -. 1.; None)
    else Some (if per_second > 0. then max 1 (int_of_float (Float.ceil ((1. -. bucket.tokens) /. per_second))) else 1)
  in
  fun c -> match take (key c) with None -> c | Some seconds -> deny seconds c

let%fixture req ?(headers = []) path = Http.make_request ~meth:Http.GET ~path ~headers ~host:"app.test" ()
let%fixture status c = (Option.value (Conn.resp c) ~default:(Http.text ~status:200 "")).Http.status

let%test "within capacity passes; over capacity → 429" =
  let rl = make ~key:(fun _ -> "k") ~capacity:2 ~per_second:0. ~now:(fun () -> 0.) () in
  let one () = status (rl (Conn.make (req "/x"))) in
  one () = 200 && one () = 200 && one () = 429

let%test "whoever takes another address of the same network for each request counts once" =
  let rl = make ~capacity:2 ~per_second:0. ~now:(fun () -> 0.) () in
  let from ip = status (rl (Conn.make (Http.make_request ~meth:Http.GET ~path:"/x" ~remote_ip:(Some ip) ()))) in
  let first = from "2001:db8:1:2::1" in
  let second = from "2001:db8:1:2::2" in
  let third = from "2001:db8:1:2:ffff::3" in
  let neighbour = from "2001:db8:1:3::1" in
  [ first; second; third; neighbour ] = [ 200; 200; 429; 200 ]

let%test "bucket refills over time" =
  let clock = ref 0. in
  let rl = make ~key:(fun _ -> "k") ~capacity:1 ~per_second:1. ~now:(fun () -> !clock) () in
  let one () = status (rl (Conn.make (req "/x"))) in
  let a = one () in
  let b = one () in
  clock := 1.0 (* +1s ⇒ +1 token *);
  let d = one () in
  a = 200 && b = 429 && d = 200

let%test "separate keys get separate buckets" =
  let rl = make ~key:(fun c -> Option.get (Conn.req_header c "x-key")) ~capacity:1 ~per_second:0. ~now:(fun () -> 0.) () in
  let one key = status (rl (Conn.make (req ~headers:[ ("x-key", key) ] "/x"))) in
  one "a" = 200 && one "b" = 200 && one "a" = 429

let%test "nobody gets another bucket by what they say of themselves" =
  let rl = make ~capacity:1 ~per_second:0. ~now:(fun () -> 0.) () in
  let one address = status (rl (Conn.make (req ~headers:[ ("x-forwarded-for", address) ] "/x"))) in
  one "1.1.1.1" = 200 && one "2.2.2.2" = 429

let%test "domains that count at the same time count right" =
  let rl = make ~key:(fun _ -> "k") ~capacity:1000 ~per_second:0. ~now:(fun () -> 0.) () in
  let some () = List.length (List.filter (fun _ -> status (rl (Conn.make (req "/x"))) = 200) (List.init 400 Fun.id)) in
  List.fold_left ( + ) 0 (List.map Domain.join (List.init 3 (fun _ -> Domain.spawn some))) = 1000

let%test "a custom ~deny renders the refusal (an API's JSON envelope) and gets the retry-after" =
  let rl =
    make ~key:(fun _ -> "k") ~capacity:1 ~per_second:0.5 ~now:(fun () -> 0.)
      ~deny:(fun ra c -> Conn.json ~status:429 ~headers:[ ("Retry-After", string_of_int ra) ] c (Printf.sprintf {|{"error":"rate limited","status":429,"retry_after":%d}|} ra))
      ()
  in
  let c1 = rl (Conn.make (req "/x")) in
  let c2 = rl (Conn.make (req "/x")) in
  status c1 = 200 && status c2 = 429
  && (match Conn.resp c2 with
     | Some r -> List.exists (fun (k, v) -> String.lowercase_ascii k = "retry-after" && v = "2") r.Http.headers
     | None -> false)

let%test "eviction is behavior-preserving: a swept full bucket recreates identically" =
  (* a key spends a token, goes fully idle past a sweep, then returns: it must see a fresh full
     bucket — same as a brand-new key — proving the GC changed nothing observable *)
  let clock = ref 0. in
  let rl = make ~key:(fun _ -> "k") ~capacity:1 ~per_second:1. ~now:(fun () -> !clock) () in
  let one () = status (rl (Conn.make (req "/x"))) in
  let a = one () (* spend the only token *) in
  clock := !clock +. sweep_interval +. 10. (* idle long enough to refill AND trigger a sweep *);
  let b = one () (* fresh full bucket ⇒ allowed *) in
  a = 200 && b = 200
