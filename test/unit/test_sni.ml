(* Sni. *)
open Sni

(* build a minimal but well-formed ClientHello carrying [host] in the SNI extension, so the parser
   is tested against a correct wire shape (round-trip), plus the fail-safe paths *)
let build_client_hello host =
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

let%test "a hello is whole with its last byte, and what is none needs no more" =
  let hello = build_client_hello "example.com" in
  let but_the_last = String.sub hello 0 (String.length hello - 1) in
  is_whole hello && is_whole "\x16\x03\x01\xff\xff" && (not (is_whole but_the_last)) && (not (is_whole "\x16\x03")) && (not (is_whole "")) && is_whole "GET / HTTP/1.1"
