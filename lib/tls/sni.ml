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

let is_whole buf =
  let n = String.length buf in
  let size = if n >= 5 then String.get_uint16_be buf 3 else 0 in
  (n > 0 && buf.[0] <> '\x16') || (n >= 5 && (size > 1 lsl 14 || n >= 5 + size))
