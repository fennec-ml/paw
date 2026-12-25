(* See the interface. That C gets no wrong lengths is seen to here. *)

external key_size : unit -> int = "paw_gcm_key_size" [@@noalloc]
external expand : string -> Bytes.t -> unit = "paw_gcm_expand" [@@noalloc]
external seal : string -> int -> string -> string -> string -> int -> Bytes.t -> int -> int -> int -> unit = "paw_gcm_seal_byte" "paw_gcm_seal" [@@noalloc]
external unseal : string -> int -> string -> string -> string -> int -> int -> Bytes.t -> int -> int -> bool = "paw_gcm_open_byte" "paw_gcm_open" [@@noalloc]

type key = { schedule : string; rounds : int }

let size = key_size ()
let is_here = size > 0
let tag_size = 16

let of_secret secret =
  if not is_here then invalid_arg "Gcm: this processor cannot do it";
  let length = String.length secret in
  if length <> 16 && length <> 24 && length <> 32 then invalid_arg "Gcm: a key has 16, 24 or 32 bytes";
  let schedule = Bytes.create size in
  expand secret schedule;
  { schedule = Bytes.unsafe_to_string schedule; rounds = (length / 4) + 6 }

(* the numbers of the blocks have 32 bits, and begin again after that *)
let check nonce length =
  if String.length nonce <> 12 then invalid_arg "Gcm: a nonce has 12 bytes";
  if length / 16 >= 0xffff_fffe then invalid_arg "Gcm: too much for one nonce"

let has length ~at n = at >= 0 && n >= 0 && at <= length - n

let authenticate_encrypt_into ~key ~nonce ?(adata = "") text ~src_off out ~dst_off ~tag_off n =
  check nonce n;
  let room = Bytes.length out in
  if not (has (String.length text) ~at:src_off n && has room ~at:dst_off n && has room ~at:tag_off tag_size) then invalid_arg "Gcm: out of bounds";
  seal key.schedule key.rounds nonce adata text src_off out dst_off tag_off n

let authenticate_encrypt ~key ~nonce ?(adata = "") text =
  let n = String.length text in
  let out = Bytes.create (n + tag_size) in
  authenticate_encrypt_into ~key ~nonce ~adata text ~src_off:0 out ~dst_off:0 ~tag_off:n n;
  Bytes.unsafe_to_string out

let authenticate_decrypt ~key ~nonce ?(adata = "") sealed =
  let n = String.length sealed - tag_size in
  check nonce n;
  if n < 0 then None
  else begin
    let out = Bytes.create n in
    if unseal key.schedule key.rounds nonce adata sealed 0 n out 0 n then Some (Bytes.unsafe_to_string out) else None
  end
