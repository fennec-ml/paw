(* Token-bucket rate limiting. Each client key holds up to [capacity] tokens, refilled at
   [per_second] tokens/sec; each request spends one. Empty bucket → 429 + Retry-After. The bucket
   table is guarded by a mutex so it is correct across the server's worker domains. *)

type bucket = { mutable tokens : float; mutable last : float }

(* best-effort client identity: the socket peer IP, else the first X-Forwarded-For hop, else a
   single shared "anon" bucket — so a misconfigured proxy fails CLOSED (one shared limit) not open *)
let default_key c =
  match Conn.remote_ip c with
  | Some ip -> Ip.counts_as ip
  | None -> (
    match Conn.req_header c "x-forwarded-for" with
    | Some f -> ( match String.split_on_char ',' f with x :: _ when String.trim x <> "" -> String.trim x | _ -> "anon")
    | None -> "anon")

(* how often the per-request path may run the O(n) GC sweep (seconds) *)
let sweep_interval = 60.0

(* Drop every FULLY-RECOVERED bucket: one whose tokens would have refilled to [cap] by [now] carries
   zero rate debt, so a later request recreates an identical full bucket — eviction is
   behavior-preserving. This is what keeps the table from growing one entry per distinct client key
   forever (a real leak / spoofed-[X-Forwarded-For] DoS vector on a long-running server). *)
let sweep_dead ~cap ~per_second ~now table =
  let dead =
    Hashtbl.fold
      (fun bk b acc -> if b.tokens +. (Float.max 0. (now -. b.last) *. per_second) >= cap then bk :: acc else acc)
      table []
  in
  List.iter (Hashtbl.remove table) dead

(* the stock denial: plain text + Retry-After. An API overrides [~deny] to answer in its own
   error envelope (the header discipline is the caller's then — keep Retry-After). *)
let default_deny retry_after c = Conn.text ~status:429 ~headers:[ ("Retry-After", string_of_int retry_after) ] c "Too Many Requests"

let make ?(key = default_key) ?(capacity = 100) ?(per_second = 10.0) ?(now = Unix.gettimeofday) ?(deny = default_deny) () : Pipeline.t =
  let table : (string, bucket) Hashtbl.t = Hashtbl.create 256 in
  let mu = Mutex.create () in
  let cap = float_of_int capacity in
  let last_sweep = ref neg_infinity in
  fun c ->
    let k = key c in
    let t = now () in
    let allowed, retry_after =
      Mutex.lock mu;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock mu)
        (fun () ->
          (* gated GC: at most once per [sweep_interval], keeping the request path amortized O(1).
             Only meaningful when buckets refill ([per_second] > 0); a no-refill limiter holds at
             most one bucket per key by design and the fixed-clock tests stay deterministic. *)
          if per_second > 0. && t -. !last_sweep >= sweep_interval then begin
            last_sweep := t;
            sweep_dead ~cap ~per_second ~now:t table
          end;
          let b =
            match Hashtbl.find_opt table k with
            | Some b -> b
            | None ->
              let b = { tokens = cap; last = t } in
              Hashtbl.replace table k b;
              b
          in
          (* refill by elapsed time (never negative if the clock jumps back), capped at capacity *)
          b.tokens <- Float.min cap (b.tokens +. (Float.max 0. (t -. b.last) *. per_second));
          b.last <- t;
          if b.tokens >= 1.0 then (b.tokens <- b.tokens -. 1.0; (true, 0))
          else
            let secs = if per_second > 0. then (1.0 -. b.tokens) /. per_second else 1.0 in
            (false, max 1 (int_of_float (Float.ceil secs))))
    in
    if allowed then c else deny retry_after c
