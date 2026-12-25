(* The frames of a websocket (RFC 6455 §5). *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong | Other of int

let opcode_of_int = function 0x0 -> Continuation | 0x1 -> Text | 0x2 -> Binary | 0x8 -> Close | 0x9 -> Ping | 0xA -> Pong | n -> Other n
let int_of_opcode = function Continuation -> 0x0 | Text -> 0x1 | Binary -> 0x2 | Close -> 0x8 | Ping -> 0x9 | Pong -> 0xA | Other n -> n

type frame = { fin : bool; rsv1 : bool; opcode : opcode; payload : string }

type read_result =
  | Frame of frame
  | Eof
  | Wrong of int

let max_message_size = 16 * 1024 * 1024

let accept_key key = Base64.encode_string (Digestif.SHA1.to_raw_string (Digestif.SHA1.digest_string (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))

(* The same for putting it on and for taking it off. Eight bytes at a time. *)
let mask_in_place bytes mask =
  let n = Bytes.length bytes in
  let four = Int64.logand (Int64.of_int32 (String.get_int32_ne mask 0)) 0xffffffffL in
  let eight = Int64.logor four (Int64.shift_left four 32) in
  let words = n / 8 in
  for i = 0 to words - 1 do
    Bytes.set_int64_ne bytes (8 * i) (Int64.logxor (Bytes.get_int64_ne bytes (8 * i)) eight)
  done;
  for i = 8 * words to n - 1 do
    Bytes.unsafe_set bytes i (Char.unsafe_chr (Char.code (Bytes.unsafe_get bytes i) lxor Char.code mask.[i land 3]))
  done

(* The length is judged before anything of the payload is waited for. *)
let read_frame ?(is_masked = true) ?(at_most = max_message_size) r =
  match
    let first = Eio.Buf_read.uint8 r in
    let second = Eio.Buf_read.uint8 r in
    let opcode = opcode_of_int (first land 0x0f) and fin = first land 0x80 <> 0 in
    let is_control = first land 0x08 <> 0 in
    let length =
      match second land 0x7f with
      | 126 -> Eio.Buf_read.BE.uint16 r
      | 127 -> ( match Int64.unsigned_to_int (Eio.Buf_read.BE.uint64 r) with Some n -> n | None -> max_int)
      | n -> n
    in
    let is_known = match opcode with Other _ -> false | _ -> true in
    if first land 0x30 <> 0 || (not is_known) || second land 0x80 <> 0 <> is_masked || (is_control && (length > 125 || (not fin) || first land 0x40 <> 0)) then Wrong 1002
    else if length > at_most then Wrong 1009
    else begin
      let mask = if is_masked then Eio.Buf_read.take 4 r else "" in
      let payload = Eio.Buf_read.take length r in
      (* [take] has made it for us alone *)
      if is_masked then mask_in_place (Bytes.unsafe_of_string payload) mask;
      Frame { fin; rsv1 = first land 0x40 <> 0; opcode; payload }
    end
  with
  | result -> result
  | exception End_of_file -> Eof

let write_frame ?mask w { fin; rsv1; opcode; payload } =
  let open Eio.Buf_write in
  uint8 w ((if fin then 0x80 else 0) lor (if rsv1 then 0x40 else 0) lor int_of_opcode opcode);
  let masked = if mask = None then 0 else 0x80 and length = String.length payload in
  if length < 126 then uint8 w (masked lor length)
  else if length < 0x10000 then begin uint8 w (masked lor 126); BE.uint16 w length end
  else begin uint8 w (masked lor 127); BE.uint64 w (Int64.of_int length) end;
  match mask with
  | None -> string w payload
  | Some mask ->
    let bytes = Bytes.of_string payload in
    mask_in_place bytes mask;
    string w mask;
    string w (Bytes.unsafe_to_string bytes)

(* ---- how it is closed (§7.4) ---- *)

let close_frame ?(reason = "") code =
  (* 125 bytes at most, and no letter cut in half *)
  let rec shorten n = if n > 0 && not (String.is_valid_utf_8 (String.sub reason 0 n)) then shorten (n - 1) else String.sub reason 0 n in
  let payload = Bytes.create 2 in
  Bytes.set_uint16_be payload 0 code;
  { fin = true; rsv1 = false; opcode = Close; payload = Bytes.unsafe_to_string payload ^ shorten (min 123 (String.length reason)) }

let may_be_said code = (code >= 1000 && code <= 1003) || (code >= 1007 && code <= 1014) || (code >= 3000 && code <= 4999)

let why_closed payload =
  match String.length payload with
  | 0 -> Ok (1005, "")
  | 1 -> Error 1002
  | n ->
    let code = String.get_uint16_be payload 0 and reason = String.sub payload 2 (n - 2) in
    if not (may_be_said code) then Error 1002 else if String.is_valid_utf_8 reason then Ok (code, reason) else Error 1007
