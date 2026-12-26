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
let%test "RFC accept-key" = accept_key "dGhlIHNhbXBsZSBub25jZQ==" = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="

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

let%fixture read_bytes ?is_masked ?at_most s = read_frame ?is_masked ?at_most (Eio.Buf_read.of_string s)
let%fixture mk ?(fin = true) ?(rsv1 = false) opcode payload = { fin; rsv1; opcode; payload }
let%test "the mask is that of the RFC" = read_bytes "\x81\x85\x37\xfa\x21\x3d\x7f\x9f\x4d\x51\x58" = Frame (mk Text "Hello")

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

let%fixture serialize write f =
  let w = Eio.Buf_write.create 256 in
  write w f;
  Eio.Buf_write.serialize_to_string w

let%fixture masked () = serialize (write_frame ~mask:"\x12\x34\x56\x78")
let%fixture roundtrip f = read_bytes ((masked ()) f)

(* Round-trip law: any well-formed data frame survives write→read. Covers fin/rsv1, all three
   data opcodes, binary payloads (Gen.char is the full 0..255 range), and the 7-bit↔16-bit length
   boundary (lengths ≤ 1000) — subsuming the old empty/short/125/126/binary/rsv1 examples. *)

let%prop "a well-formed frame survives write→read (masked)" =
  let open Hunt_prop in
  let frame_gen =
    Gen.(map
           (fun (opcode, payload, (fin, rsv1)) -> { fin; rsv1; opcode; payload })
           (triple (oneof_list [ Continuation; Text; Binary ]) (string_size (int_range 0 1000)) (pair bool bool)))
  in
  forall ~print:(fun f -> Printf.sprintf "{fin=%b rsv1=%b |payload|=%d}" f.fin f.rsv1 (String.length f.payload))
    frame_gen
    (fun f -> match roundtrip f with Frame g -> g = f | _ -> false)

(* the 64-bit length path (payload > 65535) stays an explicit example — too big to generate 100×. *)
let%test_unit "round-trip: 70000 (64-bit len)" =
  let s = String.make 70000 'd' in match roundtrip (mk Text s) with Frame g -> Hunt_unit.check "len" (g.payload = s) | _ -> failwith "decode"

let%test "from a server it comes unmasked, and only from there" =
  let plain = serialize write_frame (mk Text "hi") in
  read_bytes plain = Wrong 1002 && read_bytes ~is_masked:false plain = Frame (mk Text "hi") && read_bytes ~is_masked:false ((masked ()) (mk Text "hi")) = Wrong 1002

let%test_unit "what is no frame, or too large" =
  let wrong what code bytes = Hunt_unit.check what (read_bytes bytes = Wrong code) in
  wrong "a length below zero" 1009 "\x81\xff\x80\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00";
  wrong "one of exabytes" 1009 "\x81\xff\x7f\xff\xff\xff\xff\xff\xff\xff\x00\x00\x00\x00";
  wrong "a long control frame" 1002 ("\x88\xfe\x00\x80\x00\x00\x00\x00" ^ String.make 128 'x');
  wrong "a control frame in parts" 1002 "\x09\x81\x00\x00\x00\x00\x00";
  wrong "a compressed one" 1002 "\xc9\x80\x00\x00\x00\x00";
  wrong "a bit that means nothing" 1002 "\x91\x81\x00\x00\x00\x00\x00";
  wrong "an opcode that means nothing" 1002 "\x83\x80\x00\x00\x00\x00";
  Hunt_unit.check "as large as allowed" (match read_bytes ~at_most:5 ((masked ()) (mk Text "12345")) with Frame _ -> true | _ -> false);
  (* the payload is not there, and nobody waits for it *)
  Hunt_unit.check "larger" (read_bytes ~at_most:5 "\x81\x86" = Wrong 1009)

let%test "one that breaks off is the end" =
  let whole = (masked ()) (mk Text (String.make 300 'x')) in
  List.for_all (fun n -> read_bytes (String.sub whole 0 n) = Eof) [ 0; 1; 2; 3; 4; 7; 8; 200; String.length whole - 1 ]

(* how it is closed (§7.4) *)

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

let%test_unit "how it is closed" =
  let is what expected frame = Hunt_unit.check what (why_closed frame.payload = expected) in
  is "code and reason" (Ok (4001, "too many hares")) (close_frame ~reason:"too many hares" 4001);
  is "no more than has room, and whole letters" (Ok (1000, String.concat "" (List.init 61 (fun _ -> "ü")))) (close_frame ~reason:(String.concat "" (List.init 100 (fun _ -> "ü"))) 1000);
  Hunt_unit.check "nothing said" (why_closed "" = Ok (1005, ""));
  Hunt_unit.check "half a code" (why_closed "\003" = Error 1002);
  List.iter (fun code -> is (string_of_int code) (Error 1002) (close_frame code)) [ 0; 999; 1004; 1005; 1006; 1015; 2999; 5000 ];
  Hunt_unit.check "a reason that is no text" (why_closed "\003\232\255" = Error 1007)
