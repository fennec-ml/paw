(* How long a client is waited for. *)

type t = { timeout : Eio.Time.Timeout.t; seconds : float; now : unit -> float }

let none = { timeout = Eio.Time.Timeout.none; seconds = infinity; now = (fun () -> 0.) }

let seconds clock seconds =
  { timeout = Eio.Time.Timeout.seconds clock seconds; seconds; now = (fun () -> Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9) }

let wait t f = Eio.Time.Timeout.run_exn t.timeout f
