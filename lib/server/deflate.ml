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

let decompress ?at_most text = Flate.using inflaters (fun stream -> Flate.reset stream; Flate.run ?at_most stream (text ^ tail) No_flush)
