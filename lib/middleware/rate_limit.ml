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
