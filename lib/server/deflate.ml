(* permessage-deflate (RFC 7692), for websockets. A client begins each message anew, which spares us an inflater for every connection.
   What the server says in one go may be one stream. Each message ends with an empty block, 00 00 FF FF, which is not sent. *)

let enabled = ref true
let tail = "\x00\x00\xff\xff"

(* Level 6, zlib's own, takes twice as long and makes documents a fifth smaller. *)
let new_deflater () = Zlib.create_deflate ~level:2 ~window_bits:(-15) ()
let deflaters = Flate.keep new_deflater
let inflaters = Flate.keep (fun () -> Zlib.create_inflate ~window_bits:(-15) ())

let compress ?(first = true) text =
  if text = "" then begin
    if first then Flate.using deflaters Flate.reset;
    "\000" (* zlib says nothing at all when there is nothing new, and that is no message *)
  end
  else begin
    let out = Flate.using deflaters (fun stream -> if first then Flate.reset stream; Flate.run stream text Sync_flush) in
    if String.ends_with ~suffix:tail out then String.sub out 0 (String.length out - 4) else out
  end

let%test "compresses repetitive" = String.length (compress (String.make 5000 'a')) < 5000

let%test "small ones that look alike are much smaller together" =
  let texts = List.init 50 (Printf.sprintf {|{"msg":"added","collection":"orders","id":"Qk3vNQ8y%d","fields":{"status":"open","total":129.9},"sub":"s1"}|}) in
  let size texts = List.fold_left (fun sum text -> sum + String.length text) 0 texts in
  5 * size (List.mapi (fun k text -> compress ~first:(k = 0) text) texts) < size texts

(* The same text often goes to many clients, one after the other. It is the very same one then, so nobody has to compare its letters. *)
let last = Domain.DLS.new_key (fun () -> ref ("", ""))
let most_kept = 1024 * 1024

let once text =
  let known = Domain.DLS.get last in
  if text == fst !known then snd !known
  else begin
    let out = compress text in
    if String.length text <= most_kept then known := (text, out);
    out
  end

let%test "one text for many clients is compressed once" =
  let text = String.concat "," (List.init 500 string_of_int) in
  let first = once text in
  first == once text && once (text ^ "") = first && first = compress text && once "" = compress ""

let decompress ?at_most text = Flate.using inflaters (fun stream -> Flate.reset stream; Flate.run ?at_most stream (text ^ tail) No_flush)
(* The round-trip law, over arbitrary bytes (Gen.char is the full 0..255 range, so this covers
   binary, UTF-8, embedded NULs) and sizes up to 2 KiB (subsuming the old empty / 1-byte / utf-8 /
   binary examples in one stroke). Big messages, where the output drain loops, are the explicit
   40 KB case below: random bytes are zlib's slowest input, and 100 × 8 KiB of them cost ~40 ms. *)

let%prop "compress then decompress is the identity" =
  let open Hunt_prop in
  forall ~print:String.escaped
    Gen.(string_size (int_range 0 2048))
    (fun s -> decompress (compress s) = s)

(* the reuse is invisible: a RESET per-domain stream emits exactly a fresh stream's bytes (on the
   second and later uses, after state from earlier messages), and a garbage frame that fails to
   inflate leaves nothing behind for the next message *)

let%test "a reused stream is byte-identical to a fresh one; a failed inflate leaves no residue" =
  let fresh s =
    let out = Flate.run (Flate.stream (new_deflater ())) s Sync_flush in
    String.sub out 0 (String.length out - 4)
  in
  (* an incompressible 40 KB (an LCG's bytes) overflows the 16 KB output buffer: the drain loop runs *)
  let noise = let x = ref 12345 in String.init 40_000 (fun _ -> x := (!x * 1103515245 + 12345) land 0x7fffffff; Char.chr (!x lsr 16 land 255)) in
  let msgs = [ String.make 3000 'a'; "hello hello hello"; noise; "" ] in
  List.for_all (fun m -> compress m = fresh m) msgs
  && List.for_all (fun m -> compress m = fresh m) msgs
  && (match decompress "\xff\xfe garbage" with _ -> true | exception Failure _ -> true)
  && decompress (compress noise) = noise
  && decompress (compress "after a bad frame") = "after a bad frame"

let%test "an inflate bomb is refused as it grows, and the next message is unaffected" =
  let bomb = compress (String.make 2_000_000 '\000') in (* ~9 KB on the wire *)
  String.length bomb < 16_384
  && (match decompress ~at_most:100_000 bomb with _ -> false | exception Flate.Too_large -> true)
  && decompress ~at_most:100_000 (compress "fine") = "fine"

(* what a browser does, that has one inflater for all that comes *)
let%prop "of several in one go each comes out as it was, and the next go may begin anew" =
  let open Hunt_prop in
  forall ~print:Print.(list (list string))
    Gen.(list_size (int_range 1 4) (list_size (int_range 1 6) (string_size (int_range 0 300))))
    (fun goes ->
      let kept = Flate.stream (Zlib.create_inflate ~window_bits:(-15) ()) in
      let browser payload = Flate.run kept (payload ^ tail) No_flush in
      List.for_all (List.for_all Fun.id) (List.map (List.mapi (fun k text -> browser (compress ~first:(k = 0) text) = text)) goes))
