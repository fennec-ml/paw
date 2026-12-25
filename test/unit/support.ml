(* What several of the tests need. *)

(* The environment belongs to the whole process, so each has it back as it was. One that is empty counts as none for Paw. *)
let with_env vars test =
  let before = List.map (fun (name, _) -> (name, Option.value (Sys.getenv_opt name) ~default:"")) vars in
  let set = List.iter (fun (name, value) -> Unix.putenv name value) in
  set vars;
  Fun.protect test ~finally:(fun () -> set before)

(* the browser's side of a compressed websocket, which keeps what came before *)
let inflater () =
  let t = Zlib.create_inflate ~window_bits:(-15) () in
  fun payload -> Deflate.run t (payload ^ Deflate.tail) Zlib.No_flush
