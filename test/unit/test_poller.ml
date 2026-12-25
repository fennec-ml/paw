(* Poller. *)
open Poller

(* two ends of a connection of TCP, the first one watched *)
let connected_ ?(tick = 0.005) test =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Time.with_timeout_exn clock 10. @@ fun () ->
  run ~tick @@ fun () ->
  let door = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind door (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen door 1;
  let theirs = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.connect theirs (Unix.getsockname door);
  let ours, _ = Unix.accept door in
  Unix.close door;
  Unix.set_nonblock ours;
  let socket = watch (Option.get (current ())) ours in
  let close fd = try Unix.close fd with Unix.Unix_error _ -> () in
  Fun.protect ~finally:(fun () -> forget socket; close ours; close theirs) (fun () -> test ~clock socket theirs)

let say fd text = ignore (Unix.write_substring fd text 0 (String.length text))
let heard_ ?(room = 100) socket = let into = Cstruct.create room in let n = read socket into in Cstruct.to_string into ~len:n
let ends_ socket = match heard_ socket with _ -> false | exception End_of_file -> true

let%test_unit "what comes is read, whether somebody waits already or not, and then its end" =
  connected_ @@ fun ~clock:_ socket theirs ->
  say theirs "one";
  Hunt_unit.check_eq "at once" ~expected:"one" ~got:(heard_ socket);
  Eio.Fiber.both (fun () -> Hunt_unit.check_eq "later" ~expected:"two" ~got:(heard_ socket)) (fun () -> Eio.Fiber.yield (); say theirs "two");
  say theirs "a long one";
  Hunt_unit.check_eq "in pieces" ~expected:"a lo" ~got:(heard_ ~room:4 socket);
  Hunt_unit.check_eq "the rest" ~expected:"ng one" ~got:(heard_ socket);
  say theirs "last";
  Unix.close theirs;
  Hunt_unit.check_eq "before the end" ~expected:"last" ~got:(heard_ socket);
  Hunt_unit.check "the end, as often as one asks" (ends_ socket && ends_ socket)

(* its end is told only once, and may come together with the last that is read *)
let%test_unit "an end that has come with the last of it is not missed" =
  connected_ @@ fun ~clock socket theirs ->
  Eio.Fiber.both
    (fun () -> Hunt_unit.check_eq "first" ~expected:"one" ~got:(heard_ socket))
    (fun () -> Eio.Fiber.yield (); say theirs "one"; Unix.shutdown theirs SHUTDOWN_SEND);
  Eio.Time.sleep clock 0.01;
  Hunt_unit.check "then the end" (ends_ socket)

let%test_unit "one that takes little gets all of it, in order" =
  connected_ @@ fun ~clock socket theirs ->
  let long = String.init 5_000_000 (fun i -> Char.chr (i * 7 / 3 mod 256)) and got = Buffer.create 5_000_000 in
  let first = Bytes.of_string "the head, and what stands behind it" in
  Unix.set_nonblock theirs;
  let piece = Bytes.create 100_000 in
  let rec take () =
    match Unix.read theirs piece 0 (Bytes.length piece) with
    | 0 -> ()
    | n -> Buffer.add_subbytes got piece 0 n; if Buffer.length got < 8 + String.length long + 3 then take ()
    | exception Unix.Unix_error _ -> Eio.Time.sleep clock 0.0005; take ()
  in
  Eio.Fiber.both take (fun () ->
      write_text socket first ~len:8 long;
      let left = ref [ Cstruct.of_string "e"; Cstruct.empty; Cstruct.of_string "nd" ] in
      while Cstruct.lenv !left > 0 do left := Cstruct.shiftv !left (write socket !left) done);
  Hunt_unit.check "all" (Buffer.contents got = "the head" ^ long ^ "end")

let%test_unit "who waits too long is told so, on either side, and who is cancelled waits no more" =
  connected_ @@ fun ~clock socket theirs ->
  let late f = match f () with _ -> false | exception Eio.Time.Timeout -> true in
  Hunt_unit.check "reads" (late (fun () -> patiently socket ~seconds:0.01 (fun () -> heard_ socket)));
  Hunt_unit.check "is cancelled" (late (fun () -> Eio.Time.with_timeout_exn clock 0.01 (fun () -> heard_ socket)));
  say theirs "still";
  Hunt_unit.check_eq "and goes on" ~expected:"still" ~got:(patiently socket ~seconds:5. (fun () -> heard_ socket));
  give_up socket ~after:0.01 Exit;
  let much = String.make 10_000_000 'x' in
  Hunt_unit.check "writes" (match write_text socket Bytes.empty ~len:0 much with () -> false | exception Exit -> true)

let%test_unit "one at rest is called once, when something has come or nothing has for too long" =
  connected_ @@ fun ~clock socket theirs ->
  Eio.Switch.run @@ fun sw ->
  let told = ref [] in
  let rest_ seconds = rest ~sw socket ~seconds (fun ~ready -> told := (ready, if ready then heard_ socket else "") :: !told) in
  ignore (patiently socket ~seconds:0.001 (fun () -> try heard_ socket with Eio.Time.Timeout -> ""));
  Hunt_unit.check "nothing is there" (is_quiet socket);
  rest_ 5.;
  Eio.Time.sleep clock 0.01;
  Hunt_unit.check "nothing yet" (!told = []);
  say theirs "one";
  while !told = [] do Eio.Time.sleep clock 0.001 done;
  say theirs "two";
  Eio.Time.sleep clock 0.01;
  Hunt_unit.check "only the first" (!told = [ (true, "one") ]);
  rest_ 5.;
  Hunt_unit.check "what has come meanwhile, at once" (!told = [ (true, "two"); (true, "one") ]);
  rest_ 0.01;
  while List.length !told < 3 do Eio.Time.sleep clock 0.001 done;
  Hunt_unit.check "too long" (List.hd !told = (false, ""));
  say theirs "three";
  while List.length !told < 4 do rest_ 0.05; Eio.Time.sleep clock 0.005 done;
  Eio.Fiber.both
    (fun () -> Hunt_unit.check_eq "whoever reads then has no limit any more" ~expected:"at last" ~got:(heard_ socket))
    (fun () -> Eio.Time.sleep clock 0.12; say theirs "at last");
  forget socket;
  Hunt_unit.check "nothing goes on with one that is closed" (match heard_ socket with _ -> false | exception Invalid_argument _ -> true)

let%test "a connection on which there is always something lets others have their turn" =
  connected_ @@ fun ~clock:_ socket theirs ->
  say theirs (String.make 1000 'x');
  let turns = ref 0 in
  Eio.Fiber.first (fun () -> while true do incr turns; Eio.Fiber.yield () done) (fun () -> for _ = 1 to 1000 do ignore (heard_ ~room:1 socket) done);
  !turns > 5

(* it goes on looking for a moment, which must not become a habit *)
let%test_unit "at rest it takes no time of the processor, and others have their turn while it looks" =
  connected_ ~tick:1. @@ fun ~clock socket theirs ->
  Eio.Fiber.first (fun () -> ignore (heard_ socket)) @@ fun () ->
  let before = Sys.time () in
  Eio.Time.sleep clock 0.4;
  Hunt_unit.check "a tenth of the time at most" (Sys.time () -. before < 0.04);
  let turns = ref 0 in
  Eio.Fiber.first (fun () -> Eio.Time.sleep clock 0.02) (fun () -> while true do incr turns; Eio.Fiber.yield () done);
  Hunt_unit.check "many turns" (!turns > 100);
  say theirs "end"
