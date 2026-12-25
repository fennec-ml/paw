(* How many files the process may have open at a time. *)

external limits : unit -> int * int = "paw_open_files"
external allow : int -> unit = "paw_allow_open_files"

let limit () = fst (limits ())

(* Eio's loop fills a table with 8 bytes for each file that may be open when it begins, in every domain. macOS allows 256 unless it is
   asked for more, many a Linux 1024, and in some containers it is a thousand million, for which there is no memory. *)
let enough ~now ~most = min most (max (1 lsl 16) (min (1 lsl 20) now))

let allow_enough () =
  let now, most = limits () in
  let enough = enough ~now ~most in
  if enough <> now then try allow enough with Unix.Unix_error _ -> ()
