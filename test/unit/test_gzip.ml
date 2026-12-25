(* Gzip. *)
open Gzip

let%prop "each of them comes back as it was" = fun (s : string) ->
  gunzip (gzip s) = s && gunzip (deflate s) = s && gunzip (smallest s) = s

let%test "a text gets smaller, and it says which kind it is" =
  let text = String.make 2000 'a' in
  String.length (gzip text) < 100 && String.starts_with ~prefix:"\x1f\x8b" (gzip text) && String.starts_with ~prefix:"\x78" (deflate text)

let%test "a long one, too, that needs more than the buffers" =
  let x = ref 12345 in
  let noise = String.init 300_000 (fun _ -> x := ((!x * 1103515245) + 12345) land 0x7fffffff; Char.chr ((!x lsr 16) land 255)) in
  gunzip (gzip noise) = noise && gunzip (gzip "after it") = "after it"

let%test_unit "what is no gzip, or not only one, or without an end is refused" =
  let refused what text = Hunt_unit.check what (match gunzip text with _ -> false | exception Failure _ -> true) in
  refused "a text" "hello";
  refused "something behind it" (gzip "hello" ^ "more");
  refused "a half" (let whole = gzip (String.make 5000 'a') in String.sub whole 0 (String.length whole - 9));
  refused "nothing" "";
  let bomb = gzip (String.make 3_000_000 '\000') in
  Hunt_unit.check "one that grows without an end" (match gunzip ~at_most:100_000 bomb with _ -> false | exception Flate.Too_large -> true)

let%test "pieces are one gzip, and each is there at once" =
  let stream = stream () in
  let first = piece stream "hello " in
  let second = piece stream "world" in
  let last = ending stream in
  let reader = Flate.stream (Zlib.create_inflate ~window_bits:31 ()) in
  Flate.run reader first No_flush = "hello " && gunzip (first ^ second ^ last) = "hello world"
