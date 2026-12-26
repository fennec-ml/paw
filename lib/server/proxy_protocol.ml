(* Who a connection is for, as a proxy says before it passes anything on (haproxy.org/download/1.8/doc/proxy-protocol.txt). *)

type said = More | Wrong | Said of { from : string option; length : int }

let signature = "\r\n\r\n\x00\r\nQUIT\n"
let longest_line = 107

let is_beginning_of whole text = String.length text < String.length whole && String.starts_with ~prefix:text whole
let address text = match Unix.inet_addr_of_string text with address -> Some (Unix.string_of_inet_addr address) | exception Failure _ -> None

(* PROXY TCP4 203.0.113.7 198.51.100.1 51234 443 *)
let line text =
  match String.index_opt text '\n' with
  | None -> if String.length text >= longest_line then Wrong else More
  | Some at when at = 0 || at >= longest_line || text.[at - 1] <> '\r' -> Wrong
  | Some at -> (
    let length = at + 1 in
    match String.split_on_char ' ' (String.sub text 0 (at - 1)) with
    | "PROXY" :: "UNKNOWN" :: _ -> Said { from = None; length }
    | [ "PROXY"; ("TCP4" | "TCP6"); from; _; _; _ ] -> ( match address from with None -> Wrong | from -> Said { from; length })
    | _ -> Wrong)

(* the same in bytes: the signature, version and command, what kind of address, the length of the rest, both addresses *)
let bytes text =
  if String.length text < 16 then More
  else begin
    let kind = Char.code text.[13] lsr 4 and rest = String.get_uint16_be text 14 in
    let length = 16 + rest in
    let from size = Some (Ip.to_string (Ip.plain (Eio.Net.Ipaddr.of_raw (String.sub text 16 size)))) in
    match Char.code text.[12] with
    | (0x20 | 0x21) when rest > 2048 -> Wrong
    | (0x20 | 0x21) when String.length text < length -> More
    | 0x20 (* the proxy itself, to see whether somebody is there *) -> Said { from = None; length }
    | 0x21 when kind = 1 && rest >= 12 -> Said { from = from 4; length }
    | 0x21 when kind = 2 && rest >= 36 -> Said { from = from 16; length }
    | 0x21 when kind = 0 || kind = 3 -> Said { from = None; length }
    | _ -> Wrong
  end

let said text =
  if String.starts_with ~prefix:signature text then bytes text
  else if String.starts_with ~prefix:"PROXY " text then line text
  else if is_beginning_of signature text || is_beginning_of "PROXY " text then More
  else Wrong

let%fixture from from length = Said { from; length }
let%fixture v2 ?(command = '\x21') kind rest = signature ^ String.make 1 command ^ String.make 1 kind ^ Printf.sprintf "%c%c" (Char.chr (String.length rest lsr 8)) (Char.chr (String.length rest land 255)) ^ rest
let%fixture four = "\203\000\113\007\010\000\000\001\200\042\001\187"

let%test_unit "in letters and in bytes" =
  let is what text said_ = Hunt_unit.check what (said (text ^ "GET / HTTP/1.1") = said_) in
  is "IPv4" "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n" (from (Some "203.0.113.7") 47);
  is "IPv6" "PROXY TCP6 2001:DB8::7 ::1 51234 443\r\n" (from (Some "2001:db8::7") 38);
  is "nobody knows" "PROXY UNKNOWN\r\n" (from None 15);
  is "bytes" (v2 '\x11' four) (from (Some "203.0.113.7") 28);
  is "with more behind the addresses" (v2 '\x11' (four ^ "\x03\x00\x04abcd")) (from (Some "203.0.113.7") 35);
  is "IPv6 in bytes" (v2 '\x21' (String.make 15 '\000' ^ "\001" ^ String.make 20 '\000')) (from (Some "::1") 52);
  is "the proxy looks whether somebody is there" (v2 ~command:'\x20' '\x00' "") (from None 16);
  is "a socket that is a file" (v2 '\x31' (String.make 216 'x')) (from None 232)

let%test_unit "what is none, and what is not whole yet" =
  let wrong what text = Hunt_unit.check what (said text = Wrong) in
  wrong "a request" "GET / HTTP/1.1\r\n";
  wrong "TLS" "\x16\x03\x01";
  wrong "no address" "PROXY TCP4 example.com 198.51.100.1 51234 443\r\n";
  wrong "too few words" "PROXY TCP4 203.0.113.7\r\n";
  wrong "a line without an end" ("PROXY TCP4 " ^ String.make 200 '1');
  wrong "a line that ends otherwise" "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\n";
  wrong "another version" (v2 ~command:'\x11' '\x11' four);
  wrong "an address without its end" (v2 '\x11' "\203\000");
  wrong "longer than any is" (signature ^ "\x21\x11\xff\xff");
  List.iter
    (fun whole -> for n = 0 to String.length whole - 1 do Hunt_unit.check (Printf.sprintf "%d bytes" n) (said (String.sub whole 0 n) = More) done)
    [ "PROXY TCP4 203.0.113.7 198.51.100.1 51234 443\r\n"; v2 '\x11' four ]

let read peer =
  match said (Peer.beginning peer ~whole:(fun text -> said text <> More)) with
  | Said { from; length } -> Peer.pass_over peer length; Some from
  | Wrong | More -> None
