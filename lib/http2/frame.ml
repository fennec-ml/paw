(* The frames of HTTP/2 (RFC 9113 §4 and §6). *)

type t = { kind : int; flags : int; stream : int; payload : string }

let data = 0 and headers = 1 and priority = 2 and rst_stream = 3 and settings = 4 and push_promise = 5 and ping = 6 and goaway = 7 and window_update = 8
let continuation = 9

(* flags *)
let end_stream = 1 and ack = 1 and end_headers = 4 and padded = 8 and with_priority = 0x20

let has frame flag = frame.flags land flag <> 0

(* why something ends *)
let no_error = 0 and protocol_error = 1 and internal_error = 2 and flow_control_error = 3 and stream_closed = 5 and frame_size_error = 6
let refused_stream = 7 and cancel = 8 and compression_error = 9 and enhance_your_calm = 11 and http_1_1_required = 13

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

(* as every side has to take them, and larger ones would only make others wait *)
let longest = 16384

exception Too_long

let read r =
  let length = Eio.Buf_read.BE.uint16 r in
  let length = (length lsl 8) lor Eio.Buf_read.uint8 r in
  let kind = Eio.Buf_read.uint8 r in
  let flags = Eio.Buf_read.uint8 r in
  let stream = Int32.to_int (Eio.Buf_read.BE.uint32 r) land 0x7fffffff in
  if length > longest then raise Too_long;
  { kind; flags; stream; payload = Eio.Buf_read.take length r }

let put_head w ~kind ~flags ~stream length =
  let open Eio.Buf_write in
  BE.uint16 w (length lsr 8);
  uint8 w (length land 0xff);
  uint8 w kind;
  uint8 w flags;
  BE.uint32 w (Int32.of_int stream)

let put w ~kind ?(flags = 0) ~stream payload = put_head w ~kind ~flags ~stream (String.length payload); Eio.Buf_write.string w payload

let put_number w ~kind ~stream number =
  put_head w ~kind ~flags:0 ~stream 4;
  Eio.Buf_write.BE.uint32 w (Int32.of_int number)

(* a block of headers takes as many frames as it needs *)
let put_block w ~stream ~ends block =
  let n = Buffer.length block in
  let rec go from =
    let length = min longest (n - from) in
    let is_last = from + length = n in
    let flags = (if from = 0 && ends then end_stream else 0) lor if is_last then end_headers else 0 in
    put_head w ~kind:(if from = 0 then headers else continuation) ~flags ~stream length;
    Eio.Buf_write.string w (if from = 0 && is_last then Buffer.contents block else Buffer.sub block from length);
    if not is_last then go (from + length)
  in
  go 0

(* What a frame is about, without what fills it up and without the old priorities, which nobody goes by any more. *)
let content ?(skip = 0) frame =
  let n = String.length frame.payload in
  match if not (has frame padded) then Some (0, 0) else if n = 0 then None else Some (1, Char.code frame.payload.[0]) with
  | None -> None
  | Some (from, fill) ->
    let from = from + skip in
    if from + fill > n then None else if from = 0 && fill = 0 then Some frame.payload else Some (String.sub frame.payload from (n - from - fill))

let number text at = Int32.to_int (String.get_int32_be text at) land 0xffffffff

let put_settings w pairs =
  put_head w ~kind:settings ~flags:0 ~stream:0 (6 * List.length pairs);
  List.iter (fun (id, value) -> Eio.Buf_write.BE.uint16 w id; Eio.Buf_write.BE.uint32 w (Int32.of_int value)) pairs

let settings_in payload = List.init (String.length payload / 6) (fun i -> (String.get_uint16_be payload (6 * i), number payload ((6 * i) + 2)))
