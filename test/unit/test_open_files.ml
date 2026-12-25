(* Open_files. *)
open Open_files

let%test "more than there are by themselves" = enough ~now:256 ~most:122_880 = 65_536 && enough ~now:1024 ~most:524_288 = 65_536
let%test "but not more than there can be" = enough ~now:256 ~most:10_240 = 10_240 && enough ~now:1_048_576 ~most:122_880 = 122_880
let%test "what somebody has set stays" = enough ~now:200_000 ~most:500_000 = 200_000
let%test "a table of gigabytes helps nobody" = enough ~now:1_073_741_816 ~most:1_073_741_816 = 1_048_576

let%test_unit "a loop that begins after that has room for more files than the process was allowed before [budget 500ms: opens hundreds of files]" =
  let before = limit () in
  Fun.protect ~finally:(fun () -> allow before) @@ fun () ->
  allow 100;
  allow_enough ();
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let into = Cstruct.create 1 in
  let says _ =
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Fiber.both (fun () -> Eio.Flow.read_exact ours into) (fun () -> Eio.Fiber.yield (); Eio.Flow.copy_string "x" theirs)
  in
  List.iter says (List.init 200 Fun.id)
