(* How long a client is waited for. *)

type t = { timeout : Eio.Time.Timeout.t; seconds : float; now : unit -> float; run : 'a. (unit -> 'a) -> 'a }

let make timeout ~seconds ~now = { timeout; seconds; now; run = (fun f -> Eio.Time.Timeout.run_exn timeout f) }
let none = { timeout = Eio.Time.Timeout.none; seconds = infinity; now = (fun () -> 0.); run = (fun f -> f ()) }

let seconds clock seconds =
  make (Eio.Time.Timeout.seconds clock seconds) ~seconds ~now:(fun () -> Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9)

let wait t f = t.run f
