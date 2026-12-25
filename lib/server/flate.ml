(* zlib, for whole texts. A stream of it takes 256 KB and has to be prepared, which costs more than most texts do. Each domain keeps
   one of a kind with its buffers, and resets it. *)

let bytes n = Bigarray.Array1.create Bigarray.char Bigarray.c_layout n

type 'a stream = { zlib : 'a Zlib.t; input : Bigstringaf.t (* a longer text gets one of its own *); output : Bigstringaf.t; mutable has_ended : bool; mutable is_taken : bool }

let stream ?(input = 0x10000) ?(output = 0x4000) zlib = { zlib; input = bytes input; output = bytes output; has_ended = false; is_taken = false }

type 'a kept = { make : unit -> 'a Zlib.t; here : 'a stream Domain.DLS.key }

let keep make = { make; here = Domain.DLS.new_key (fun () -> stream (make ())) }

(* zlib lets other threads of the domain run while it works, and one of them may want it, too *)
let using kept f =
  let here = Domain.DLS.get kept.here in
  if here.is_taken then f (stream (kept.make ()))
  else begin
    here.is_taken <- true;
    match f here with
    | result -> here.is_taken <- false; result
    | exception e -> here.is_taken <- false; raise e
  end

let reset stream = stream.has_ended <- false; Zlib.reset stream.zlib

exception Too_large

let run ?(at_most = max_int) ({ zlib; output; _ } as stream) text flush =
  let n = String.length text in
  let input = if n <= Bigstringaf.length stream.input then stream.input else bytes n in
  Bigstringaf.blit_from_string text ~src_off:0 input ~dst_off:0 ~len:n;
  zlib.in_buf <- input;
  zlib.in_ofs <- 0;
  zlib.in_len <- n;
  zlib.out_buf <- output;
  let room = Bigstringaf.length output in
  let result = Buffer.create (max 64 (min at_most (n / 2))) in
  let rec go () =
    zlib.out_ofs <- 0;
    zlib.out_len <- room;
    let status = Zlib.flate zlib flush in
    if zlib.out_ofs > 0 then Buffer.add_string result (Bigstringaf.substring output ~off:0 ~len:zlib.out_ofs);
    if Buffer.length result > at_most then raise Too_large;
    match status with
    | Zlib.Stream_end -> stream.has_ended <- true; Buffer.contents result
    | Buf_error (* it has no more to say *) -> Buffer.contents result
    | Ok -> if zlib.in_len > 0 || zlib.out_len = 0 || flush = Finish then go () else Buffer.contents result
    | Need_dict -> failwith "zlib: it wants a dictionary"
    | Data_error why -> failwith ("zlib: " ^ why)
  in
  go ()

let is_over stream = stream.has_ended && stream.zlib.in_len = 0
