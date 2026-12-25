(** Pure HTTP semantics — content-encoding negotiation, conditional requests, and
    Range parsing (RFC 7230/7231/7232/7233). Stdlib only; the server layer wires
    these to IO.

    {[
      module Sem = Http_semantics

      let etag = Sem.make_etag (Digest.to_hex (Digest.string body)) in
      if Sem.if_none_match_satisfied ~etag req_headers then `Not_modified (* 304 *)
      else
        match Sem.negotiate_encoding ~accept:(Sem.header req_headers "accept-encoding") () with
        | Sem.Gzip -> `Send_gzip
        | _ -> `Send_identity
    ]} *)

(** Case-insensitive header lookup over an assoc list. *)
val header : (string * string) list -> string -> string option

(** A content-coding the server supports. *)
type encoding = Identity | Gzip | Deflate | Brotli

(** The wire token for an encoding (["gzip"], ["deflate"], ["br"], ["identity"]). *)
val encoding_token : encoding -> string

(** Pick the best supported encoding given an [Accept-Encoding] value (q-values
    honoured; ["*"] handled; q=0 forbids). Absent/empty header
    or no acceptable coding yields {!Identity}.
    @param available what there is, the best first; [[Gzip; Deflate]] without it *)
val negotiate_encoding : ?accept:string option -> ?available:encoding list -> unit -> encoding

(** Wrap a content-hash hex string as a strong, quoted ETag. *)
val make_etag : string -> string

(** [If-None-Match] satisfied for [etag] (handles ["*"], lists, and W/ weak
    prefixes for cache validation). *)
val if_none_match_satisfied : etag:string -> (string * string) list -> bool

(** [If-Modified-Since] satisfied: true (=> 304) when [mtime] (epoch seconds) is
    not newer than the client's date. Malformed/absent date => false. *)
val if_modified_since_satisfied : mtime:float -> (string * string) list -> bool

(** A resolved, inclusive byte range. *)
type range = { first : int; last : int }

(** Parse a single-range [Range] header against a body of length [len]:
    - [`None] — no/declined range (absent, non-bytes unit, or multi-range)
    - [`Range r] — a satisfiable range, clamped to the body
    - [`Unsatisfiable] — caller should answer 416 *)
val parse_range :
  len:int -> (string * string) list -> [ `None | `Range of range | `Unsatisfiable ]

(** The same ETag for something that is as good, but not the same to the byte, such as the compressed form of a page. *)
val weak : string -> string

(** What the client has is still good: by [If-None-Match], or without that by [If-Modified-Since]. *)
val not_modified : etag:string option -> mtime:float option -> (string * string) list -> bool

(** What to send to a client that asks for something of this length: nothing, for it has it already; all of it; a part; or that there is
    no such part. A part is only for whoever has the beginning of the same, if [If-Range] says which that is. *)
val portion :
  etag:string option -> mtime:float option -> length:int -> (string * string) list -> [ `Not_modified | `Whole | `Part of range | `Unsatisfiable ]
