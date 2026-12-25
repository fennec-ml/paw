(* Ws. *)
open Ws

let serialize_ write f =
  let w = Eio.Buf_write.create 256 in
  write w f;
  Eio.Buf_write.serialize_to_string w

let read_bytes_ ?is_masked ?at_most s = read_frame ?is_masked ?at_most (Eio.Buf_read.of_string s)

let masked_ = serialize_ (write_frame ~mask:"\x12\x34\x56\x78")
let roundtrip_ f = read_bytes_ (masked_ f)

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

let%test "from a server it comes unmasked, and only from there" =
  let plain = serialize_ write_frame (mk_ Text "hi") in
  read_bytes_ plain = Wrong 1002 && read_bytes_ ~is_masked:false plain = Frame (mk_ Text "hi") && read_bytes_ ~is_masked:false (masked_ (mk_ Text "hi")) = Wrong 1002

let%test "the mask is that of the RFC" = read_bytes_ "\x81\x85\x37\xfa\x21\x3d\x7f\x9f\x4d\x51\x58" = Frame (mk_ Text "Hello")

let%test_unit "what is no frame, or too large" =
  let wrong what code bytes = Hunt_unit.check what (read_bytes_ bytes = Wrong code) in
  wrong "a length below zero" 1009 "\x81\xff\x80\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00";
  wrong "one of exabytes" 1009 "\x81\xff\x7f\xff\xff\xff\xff\xff\xff\xff\x00\x00\x00\x00";
  wrong "a long control frame" 1002 ("\x88\xfe\x00\x80\x00\x00\x00\x00" ^ String.make 128 'x');
  wrong "a control frame in parts" 1002 "\x09\x81\x00\x00\x00\x00\x00";
  wrong "a compressed one" 1002 "\xc9\x80\x00\x00\x00\x00";
  wrong "a bit that means nothing" 1002 "\x91\x81\x00\x00\x00\x00\x00";
  wrong "an opcode that means nothing" 1002 "\x83\x80\x00\x00\x00\x00";
  Hunt_unit.check "as large as allowed" (match read_bytes_ ~at_most:5 (masked_ (mk_ Text "12345")) with Frame _ -> true | _ -> false);
  (* the payload is not there, and nobody waits for it *)
  Hunt_unit.check "larger" (read_bytes_ ~at_most:5 "\x81\x86" = Wrong 1009)

let%test "one that breaks off is the end" =
  let whole = masked_ (mk_ Text (String.make 300 'x')) in
  List.for_all (fun n -> read_bytes_ (String.sub whole 0 n) = Eof) [ 0; 1; 2; 3; 4; 7; 8; 200; String.length whole - 1 ]

let%test_unit "how it is closed" =
  let is what expected frame = Hunt_unit.check what (why_closed frame.payload = expected) in
  is "code and reason" (Ok (4001, "too many hares")) (close_frame ~reason:"too many hares" 4001);
  is "no more than has room, and whole letters" (Ok (1000, String.concat "" (List.init 61 (fun _ -> "ü")))) (close_frame ~reason:(String.concat "" (List.init 100 (fun _ -> "ü"))) 1000);
  Hunt_unit.check "nothing said" (why_closed "" = Ok (1005, ""));
  Hunt_unit.check "half a code" (why_closed "\003" = Error 1002);
  List.iter (fun code -> is (string_of_int code) (Error 1002) (close_frame code)) [ 0; 999; 1004; 1005; 1006; 1015; 2999; 5000 ];
  Hunt_unit.check "a reason that is no text" (why_closed "\003\232\255" = Error 1007)
