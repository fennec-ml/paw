(* The zero-copy request-HEAD parser: a thin OCaml face over the hand-crafted C stub
   ({!file:http_parse_stubs.c}). It scans the request line + headers in place over an Eio buffer and
   writes byte offsets into a preallocated int array — zero allocation, reentrant (parallel-safe),
   and crash-safe (every byte read is bounds-checked in C). See the C file for the full contract. *)

(* [parse buf off len out maxh] parses the request head in [buf]'s window [off, off+len) into [out]
   (capacity [7 + 4*maxh]). Returns the head byte length, or {!incomplete}/{!malformed}/{!too_many}. *)
external parse : Bigstringaf.t -> int -> int -> int array -> int -> int = "paw_http_parse" [@@noalloc]

let incomplete = -1
let malformed = -2
let too_many = -3

let max_headers = 100 (* mirrors the prior max_header_count *)
let out_size = 7 + (4 * max_headers)
let make_out () : int array = Array.make out_size 0
