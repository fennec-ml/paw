(* Ws. *)
open Ws

let serialize_ write f =
  let w = Eio.Buf_write.create 256 in
  write w f;
  Eio.Buf_write.serialize_to_string w

let read_bytes_ s = read_frame (Eio.Buf_read.of_string s)

let roundtrip_ f = read_bytes_ (serialize_ write_masked_frame f)

let mk_ ?(fin = true) ?(rsv1 = false) opcode payload = { fin; rsv1; opcode; payload }

let%test "RFC accept-key" = accept_key "dGhlIHNhbXBsZSBub25jZQ==" = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="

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
    (fun f -> match roundtrip_ f with Frame g -> g = f | _ -> false)

(* the 64-bit length path (payload > 65535) stays an explicit example — too big to generate 100×. *)
let%test_unit "round-trip: 70000 (64-bit len)" =
  let s = String.make 70000 'd' in match roundtrip_ (mk_ Text s) with Frame g -> Hunt_unit.check "len" (g.payload = s) | _ -> failwith "decode"

let%test "unmasked frame → protocol error" =
  match read_bytes_ (serialize_ write_frame (mk_ Text "hi")) with Protocol_error _ -> true | _ -> false

let%test "huge 64-bit length → protocol error" =
  match read_bytes_ "\x81\xff\x80\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00" with Protocol_error _ -> true | _ -> false

let%test "oversized control frame → protocol error" =
  match read_bytes_ ("\x88\xfe\x00\x80\x00\x00\x00\x00" ^ String.make 128 'x') with Protocol_error _ -> true | _ -> false

let%test "fragmented control → protocol error" =
  match read_bytes_ "\x09\x81\x00\x00\x00\x00\x00" with Protocol_error _ -> true | _ -> false

let%test "reserved bits → protocol error" =
  match read_bytes_ "\x91\x81\x00\x00\x00\x00\x00" with Protocol_error _ -> true | _ -> false

let%test "empty → Eof" = match read_bytes_ "" with Eof -> true | _ -> false

let%test "close_frame opcode" = (close_frame ~code:1002 ()).opcode = Close
let%test "close_frame code bytes" = (close_frame ~code:1002 ()).payload = "\x03\xea"
