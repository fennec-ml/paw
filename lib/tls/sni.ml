(* The name in the first thing that a client says with TLS (RFC 8446, 4.1.2 and RFC 6066, 3). It has looked the same since TLS 1.0. *)

let host_of_client_hello hello =
  (* What is read beyond the end raises, and there is no name then. *)
  let byte at = Char.code hello.[at] and two at = String.get_uint16_be hello at in
  (* each of these begins with its length *)
  let behind_one at = at + 1 + byte at and behind_two at = at + 2 + two at in
  let is_handshake = 22 and is_client_hello = 1 and is_name = 0 in
  match
    if byte 0 <> is_handshake || byte 5 <> is_client_hello then raise Not_found;
    let session = 5 + 4 + 2 + 32 in
    let extensions = behind_one (behind_two (behind_one session)) in
    let ends = extensions + 2 + two extensions in
    let rec name at =
      if at + 4 > ends then raise Not_found
      else if two at <> is_name then name (at + 4 + two (at + 2))
      else begin
        let kind = at + 6 in
        if byte kind <> 0 then raise Not_found;
        String.sub hello (kind + 3) (two (kind + 1))
      end
    in
    name (extensions + 2)
  with
  | "" | (exception (Not_found | Invalid_argument _)) -> None
  | name -> Some name

(* build a minimal but well-formed ClientHello carrying [host] in the SNI extension, so the parser
   is tested against a correct wire shape (round-trip), plus the fail-safe paths *)

let%fixture build_client_hello host =
  let b = Buffer.create 96 in
  let u16 v = Buffer.add_char b (Char.chr ((v lsr 8) land 0xff)); Buffer.add_char b (Char.chr (v land 0xff)) in
  let hl = String.length host in
  let sni_entry = 1 + 2 + hl in           (* nameType(1) + len(2) + host *)
  let sni_data = 2 + sni_entry in          (* list_len(2) + entry *)
  let ext = 2 + 2 + sni_data in            (* extType(2) + extLen(2) + data *)
  let body = 2 + 32 + 1 + 2 + 2 + 1 + 1 + 2 + ext in (* ver+random+sid+suites+comp+extLen+ext *)
  Buffer.add_char b '\x16'; u16 0x0301; u16 (4 + body);    (* record: handshake, len *)
  Buffer.add_char b '\x01';                                 (* hsType ClientHello *)
  Buffer.add_char b '\x00'; u16 body;                       (* hs len (3 bytes: 0 + u16) *)
  u16 0x0303;                                               (* client version *)
  Buffer.add_string b (String.make 32 '\x00');             (* random *)
  Buffer.add_char b '\x00';                                 (* session id len 0 *)
  u16 2; u16 0x1301;                                        (* cipher suites *)
  Buffer.add_char b '\x01'; Buffer.add_char b '\x00';       (* compression: null *)
  u16 ext;                                                  (* extensions total len *)
  u16 0; u16 sni_data;                                      (* ext type 0 (server_name), ext len *)
  u16 sni_entry; Buffer.add_char b '\x00'; u16 hl; Buffer.add_string b host; (* list, host entry *)
  Buffer.contents b

let%test "SNI parser extracts the hostname from a ClientHello (round-trip)" =
  host_of_client_hello (build_client_hello "tenant.example.com") = Some "tenant.example.com"
  && host_of_client_hello (build_client_hello "a.io") = Some "a.io"

let%test "SNI parser is fail-safe on junk / truncation / non-handshake" =
  host_of_client_hello "" = None
  && host_of_client_hello "\x17\x03\x03\x00\x01x" = None (* not a handshake record *)
  && host_of_client_hello (String.sub (build_client_hello "x.com") 0 20) = None (* truncated *)

let is_whole buf =
  let n = String.length buf in
  let size = if n >= 5 then String.get_uint16_be buf 3 else 0 in
  (n > 0 && buf.[0] <> '\x16') || (n >= 5 && (size > 1 lsl 14 || n >= 5 + size))

let%test "a hello is whole with its last byte, and what is none needs no more" =
  let hello = build_client_hello "example.com" in
  let but_the_last = String.sub hello 0 (String.length hello - 1) in
  is_whole hello && is_whole "\x16\x03\x01\xff\xff" && (not (is_whole but_the_last)) && (not (is_whole "\x16\x03")) && (not (is_whole "")) && is_whole "GET / HTTP/1.1"
