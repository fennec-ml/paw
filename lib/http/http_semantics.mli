(** What a client says of the answer that it wants: compressed or not ([Accept-Encoding]), only if it has changed ([ETag]), only a part of it
    ([Range]).

    {[
      let answer ~etag headers page =
        match Http_semantics.portion ~etag:(Some etag) ~mtime:None ~length:(String.length page) headers with
        | `Not_modified -> Http.respond ~status:304 ""
        | `Part { first; last } -> Http.respond ~status:206 (String.sub page first (last - first + 1))
        | `Unsatisfiable -> Http.respond ~status:416 ""
        | `Whole -> Http.respond page
    ]} *)

type encoding = Identity | Gzip | Deflate | Brotli

(** As a header has it: ["gzip"], ["deflate"], ["br"], ["identity"]. *)
val encoding_token : encoding -> string

(** The best one that the client takes, by its [Accept-Encoding], or {!Identity}.
    @param available what there is, the best first; [[Gzip; Deflate]] without it *)
val negotiate_encoding : ?accept:string option -> ?available:encoding list -> unit -> encoding

(** The [ETag] for something with this hash. *)
val make_etag : string -> string

(** Whether [If-None-Match] names this one. *)
val if_none_match_satisfied : etag:string -> (string * string) list -> bool

(** Whether it has not changed since the date in [If-Modified-Since]. *)
val if_modified_since_satisfied : mtime:float -> (string * string) list -> bool

(** Both bytes belong to it. *)
type range = { first : int; last : int }

(** What [Range] asks for, of something that has [len] bytes. Several parts at once are not given, which is [`None] as if nobody had asked.
    [`Unsatisfiable] is for a part that is beyond the end. *)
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
