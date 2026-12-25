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
let smallest text = Flate.run (Flate.stream (Zlib.create_deflate ~level:9 ~window_bits:(window + as_gzip) ())) text Finish

let gunzip ?at_most text =
  Flate.using inflates (fun stream ->
      Flate.reset stream;
      let result = Flate.run ?at_most stream text No_flush in
      if Flate.is_over stream then result else failwith "zlib: it does not end where it should")

(* Many of these can be open at once, so each is content with an eighth of the memory. *)
type stream = Zlib.deflate Flate.stream

let stream () = Flate.stream ~input:1024 ~output:4096 (Zlib.create_deflate ~level:quickly ~window_bits:(12 + as_gzip) ~memory:5 ())
let piece stream text = Flate.run stream text Sync_flush
let ending stream = Flate.run stream "" Finish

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
