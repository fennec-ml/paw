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

let%fixture hex text = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq text)))

(* FIPS 180-4, and the second case of RFC 4231 *)
let%test "what was published with it" =
  hex (digest "abc") = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  && hex (digest "") = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  && hex (hmac ~key:"Jefe" "what do ya want for nothing?") = "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"

let%fixture some n = String.init n (fun _ -> Char.chr (Random.int 256))

(* where a block ends, and where the length fits behind the text, are ways of their own *)
let%test "every length is as the library has it, of a text and of a key" =
  let theirs = Digestif.SHA256.(fun text -> to_raw_string (digest_string text)) in
  let theirs_hmac ~key text = Digestif.SHA256.(to_raw_string (hmac_string ~key text)) in
  List.for_all
    (fun n -> let text = some n in digest text = theirs text)
    (List.init 400 Fun.id)
  && List.for_all (fun n -> let key = some n and text = some (n * 3) in hmac ~key text = theirs_hmac ~key text) (List.init 200 Fun.id)
