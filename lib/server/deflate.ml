(* permessage-deflate (RFC 7692) for the websocket transport, on real zlib (raw
   DEFLATE, window_bits = -15). A client begins each message anew, which spares us
   an inflater for every connection. What the server says in one go may be one stream.

     send:    deflate(payload) with Z_SYNC_FLUSH, drop the trailing 00 00 FF FF
     receive: append 00 00 FF FF to the RSV1 payload, then inflate

   zlib's Sync_flush ends a message with a non-final, byte-aligned empty stored
   block (the 00 00 FF FF marker) — exactly what browsers expect, unlike a BFINAL
   stream. This is required for real Meteor/DDP interop (the stock client
   negotiates permessage-deflate). *)

let enabled = ref true
let tail = "\x00\x00\xff\xff"

(* Per-message cost: a zlib deflate stream is ~256 KB of state to allocate and initialise, so every
   compressed message building (and finalising) its own was the bulk of the work. A RESET stream gives
   the same bytes as a fresh one; so each domain keeps one deflater, one inflater and their I/O buffers,
   and resets them. Safe without a lock: [run] is a synchronous C loop, so no other fiber on this domain can interleave
   mid-stream; a stream a failed message left dirty is reset by the next. *)
let cap = 0x4000
let keep_in = 0x10000 (* input buffer kept per domain up to this; a bigger message allocates its own *)
let bigstring n = Bigarray.Array1.create Bigarray.Char Bigarray.C_layout n
(* Level 6, zlib's own, takes twice as long and makes documents a fifth smaller. *)
let new_deflater () = Zlib.create_deflate ~level:2 ~window_bits:(-15) ()
let deflater = Domain.DLS.new_key new_deflater
let inflater = Domain.DLS.new_key (fun () -> Zlib.create_inflate ~window_bits:(-15) ())
let out_buf = Domain.DLS.new_key (fun () -> bigstring cap)
let in_buf = Domain.DLS.new_key (fun () -> bigstring keep_in)

exception Too_large

(* drive zlib's [flate] over a whole string, collecting all output; past [limit] bytes of output it
   stops with [Too_large] (an inflate bomb is refused as it grows, never materialised) *)
let run ?(limit = max_int) (t : 'a Zlib.t) (input : string) (fl : Zlib.flush) : string =
  let n = String.length input in
  let inbuf = if n <= keep_in then Domain.DLS.get in_buf else bigstring n in
  if n > 0 then Bigstringaf.blit_from_string input ~src_off:0 inbuf ~dst_off:0 ~len:n;
  t.Zlib.in_buf <- inbuf;
  t.Zlib.in_ofs <- 0;
  t.Zlib.in_len <- n;
  let out = Domain.DLS.get out_buf in
  let buf = Buffer.create (max 16 n) in
  let rec loop () =
    t.Zlib.out_buf <- out;
    t.Zlib.out_ofs <- 0;
    t.Zlib.out_len <- cap;
    let st = Zlib.flate t fl in
    if t.Zlib.out_ofs > 0 then
      Buffer.add_string buf (Bigstringaf.substring out ~off:0 ~len:t.Zlib.out_ofs);
    if Buffer.length buf > limit then raise Too_large;
    match st with
    | Zlib.Stream_end -> Buffer.contents buf
    | Zlib.Buf_error -> Buffer.contents buf (* no progress possible -> done *)
    | Zlib.Ok -> if t.Zlib.in_len > 0 || t.Zlib.out_len = 0 then loop () else Buffer.contents buf
    | Zlib.Need_dict -> failwith "zlib: need dict"
    | Zlib.Data_error m -> failwith ("zlib: " ^ m)
  in
  loop ()

(* Compress a message body for a permessage-deflate frame (RSV1=1). With [~first:false] it may refer to the messages before it, which
   makes small ones much smaller, and is quicker. That is for a client that keeps them, and only as long as nobody else has used the
   deflater of this domain: the messages of one go have to follow each other without a pause. *)
let compress ?(first = true) (payload : string) : string =
  let t = Domain.DLS.get deflater in
  if first then Zlib.reset t;
  if payload = "" then "\000" (* zlib says nothing at all when there is nothing new, and that is no message *)
  else
    let out = run t payload Zlib.Sync_flush in
    let n = String.length out in
    if n >= 4 && String.sub out (n - 4) 4 = tail then String.sub out 0 (n - 4) else out

(* decompress a permessage-deflate frame body (RSV1 set). The peer controls the ratio (DEFLATE
   expands zeros ~1000:1), so the caller passes the message limit: [Too_large] past it, [Failure] on
   a corrupt stream. *)
let decompress ?limit (payload : string) : string =
  let t = Domain.DLS.get inflater in
  Zlib.reset t;
  run ?limit t (payload ^ tail) Zlib.No_flush
