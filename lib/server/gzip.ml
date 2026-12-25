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
