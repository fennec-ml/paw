(* Out. *)

let%test "all goes out in its order, whether it is short or long" =
  let sent = Buffer.create 1000 and expected = Buffer.create 1000 in
  let out = Out.make (fun buffer ~len text -> Buffer.add_subbytes sent buffer 0 len; Buffer.add_string sent text) in
  let put text = Out.string out text; Buffer.add_string expected text in
  List.iter (fun n -> put (String.init n (fun i -> Char.chr (97 + ((i + n) mod 26))))) [ 3; 0; 15_000; 5_000; 31_000; 100_000; 1; 32_768; 7 ];
  Hunt_unit.check "the last waits" (Out.pending out = 7);
  Out.flush out;
  Out.rest out;
  put "again";
  Out.flush out;
  Out.pending out = 0 && Buffer.contents sent = Buffer.contents expected
