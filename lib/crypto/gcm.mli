(** AES-GCM with what the processor has for it. Our library has that for Intel and AMD, and this has it for ARM.

    It is to be used only if {!is_here}: what does the same without help is in [Mirage_crypto.AES.GCM].

    {[
      let key = Gcm.of_secret (String.make 16 'k') and nonce = String.make 12 'n' in
      assert (Gcm.authenticate_decrypt ~key ~nonce (Gcm.authenticate_encrypt ~key ~nonce "hello") = Some "hello")
    ]} *)

type key

(** This processor can do it. *)
val is_here : bool

(** It has 16, 24 or 32 bytes. With another length, or if not {!is_here}, this raises [Invalid_argument]. *)
val of_secret : string -> key

(** How many bytes longer it is when it is encrypted: 16. *)
val tag_size : int

(** The same text encrypted, and its tag behind it. No nonce may be used twice with a key.
    @param nonce 12 bytes, and with any other length this raises [Invalid_argument]
    @param adata is not encrypted, and has to be the same when it is decrypted *)
val authenticate_encrypt : key:key -> nonce:string -> ?adata:string -> string -> string

(** The same into a buffer that is there: [len] bytes from [src_off] on are put to [dst_off], and the tag to [tag_off]. This
    raises [Invalid_argument] also if one of them is not there as a whole. *)
val authenticate_encrypt_into :
  key:key -> nonce:string -> ?adata:string -> string -> src_off:int -> Bytes.t -> dst_off:int -> tag_off:int -> int -> unit

(** What was encrypted, or [None] if this is not what was made with that key, nonce and [adata]. *)
val authenticate_decrypt : key:key -> nonce:string -> ?adata:string -> string -> string option
