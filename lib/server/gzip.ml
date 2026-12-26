(* What is compressed for HTTP. *)

(* Level 6, which zlib has by itself, takes twice as long for a page and makes it an eighth smaller. *)
let quickly = 3
let window = 15
let as_gzip = 16

let gzips = Flate.keep (fun () -> Zlib.create_deflate ~level:quickly ~window_bits:(window + as_gzip) ())
let deflates = Flate.keep (fun () -> Zlib.create_deflate ~level:quickly ~window_bits:window ())
let inflates = Flate.keep (fun () -> Zlib.create_inflate ~window_bits:(window + 32 (* either *)) ())
let anew kept text = Flate.using kept (fun stream -> Flate.reset stream; Flate.run stream text Finish)
let gzip text = anew gzips text
let deflate text = anew deflates text
let%test "a text gets smaller, and it says which kind it is" =
  let text = String.make 2000 'a' in
  String.length (gzip text) < 100 && String.starts_with ~prefix:"\x1f\x8b" (gzip text) && String.starts_with ~prefix:"\x78" (deflate text)

let smallest text = Flate.run (Flate.stream (Zlib.create_deflate ~level:9 ~window_bits:(window + as_gzip) ())) text Finish

let gunzip ?at_most text =
  Flate.using inflates (fun stream ->
      Flate.reset stream;
      let result = Flate.run ?at_most stream text No_flush in
      if Flate.is_over stream then result else failwith "zlib: it does not end where it should")

let%prop "each of them comes back as it was" = fun (s : string) ->
  gunzip (gzip s) = s && gunzip (deflate s) = s && gunzip (smallest s) = s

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

(* Many of these can be open at once, so each is content with an eighth of the memory. *)
type stream = Zlib.deflate Flate.stream

let stream () = Flate.stream ~input:1024 ~output:4096 (Zlib.create_deflate ~level:quickly ~window_bits:(12 + as_gzip) ~memory:5 ())
let piece stream text = Flate.run stream text Sync_flush
let ending stream = Flate.run stream "" Finish
let%test "pieces are one gzip, and each is there at once" =
  let stream = stream () in
  let first = piece stream "hello " in
  let second = piece stream "world" in
  let last = ending stream in
  let reader = Flate.stream (Zlib.create_inflate ~window_bits:31 ()) in
  Flate.run reader first No_flush = "hello " && gunzip (first ^ second ^ last) = "hello world"

(* Zlib works in the memory of whoever reads, so nothing is copied. One file can stand behind another, as [cat] makes it. *)
let unpacked ~broken source =
  let zlib = Zlib.create_inflate ~window_bits:(window + 32) () in
  let input = Cstruct.create 0x4000 in
  zlib.in_len <- 0; (* it begins with -1 *)
  let has_begun = ref false and is_whole = ref true (* what came so far *) and has_more = ref false in
  let rec read into =
    if zlib.in_len = 0 && not !has_more then begin
      match Eio.Flow.single_read source input with
      | n ->
        if !is_whole && !has_begun then Zlib.reset zlib;
        has_begun := true;
        is_whole := false;
        zlib.in_buf <- input.buffer;
        zlib.in_ofs <- input.off;
        zlib.in_len <- n
      | exception End_of_file -> if !is_whole then raise End_of_file else broken "it ends in the middle"
    end
    else if !is_whole then begin
      let { Zlib.in_ofs; in_len; _ } = zlib in
      Zlib.reset zlib;
      is_whole := false;
      zlib.in_buf <- input.buffer;
      zlib.in_ofs <- in_ofs;
      zlib.in_len <- in_len
    end;
    zlib.out_buf <- into.Cstruct.buffer;
    zlib.out_ofs <- into.off;
    zlib.out_len <- into.len;
    (match Zlib.flate zlib No_flush with
     | Stream_end -> is_whole := true
     | Ok | Buf_error -> ()
     | Need_dict -> broken "it wants a dictionary"
     | Data_error why -> broken why);
    has_more := (not !is_whole) && zlib.out_len = 0;
    match into.len - zlib.out_len with 0 -> read into | n -> n
  in
  Body.from read

let%prop "what comes in pieces is unpacked in pieces" = fun (texts : string list) (from : int) (into : int) ->
  let from = 1 + (abs from mod 50) and into = 1 + (abs into mod 50) in
  let packed = String.concat "" (List.map gzip texts) and at = ref 0 in
  let source =
    Body.from (fun room ->
        let n = min (min from (Cstruct.length room)) (String.length packed - !at) in
        if n = 0 then raise End_of_file;
        Cstruct.blit_from_string packed !at room 0 n;
        at := !at + n;
        n)
  in
  let unpacked = unpacked ~broken:failwith source and got = Buffer.create 100 and piece = Cstruct.create into in
  let rec go () = match Eio.Flow.single_read unpacked piece with n -> Buffer.add_string got (Cstruct.to_string piece ~len:n); go () | exception End_of_file -> () in
  go ();
  Buffer.contents got = String.concat "" texts
