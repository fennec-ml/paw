(* See the interface. *)

external is_here : unit -> bool = "paw_sha256_is_here" [@@noalloc]
external of_both : string -> string -> Bytes.t -> unit = "paw_sha256" [@@noalloc]

module Theirs = Digestif.SHA256

let is_here = is_here ()
let of_both first second = let out = Bytes.create 32 in of_both first second out; Bytes.unsafe_to_string out
let digest text = if is_here then of_both text "" else Theirs.(to_raw_string (digest_string text))

let mixed key byte = String.init 64 (fun i -> Char.unsafe_chr (byte lxor if i < String.length key then Char.code key.[i] else 0))

let hmac ~key text =
  if is_here then begin
    let key = if String.length key > 64 then digest key else key in
    of_both (mixed key 0x5c) (of_both (mixed key 0x36) text)
  end
  else Theirs.(to_raw_string (hmac_string ~key text))
