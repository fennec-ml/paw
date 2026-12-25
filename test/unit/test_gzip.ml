(* Gzip. *)
open Gzip

(* gzip emits a well-formed RFC 1952 stream for ANY input (incl. empty + arbitrary bytes) —
   subsumes the old "magic" and "empty input ok" examples. *)
let%prop "gzip output always carries the gzip magic" = fun (s : string) ->
  let g = gzip s in String.length g >= 2 && g.[0] = '\x1f' && g.[1] = '\x8b'
let%test "gzip shrinks repetitive" =
  String.length (gzip (String.make 2000 'a')) < 2000

(* deflate emits a zlib-wrapped stream (0x78 header) for ANY input — subsumes the old
   "zlib header" and "empty input ok" examples. *)
let%prop "deflate output always carries the zlib header" = fun (s : string) ->
  let d = deflate s in String.length d >= 1 && Char.code d.[0] = 0x78
let%test "deflate shrinks" =
  String.length (deflate (String.make 2000 'b')) < 2000
let%test "gzip level produces valid output" =
  let g1 = gzip ~level:1 (String.make 2000 'c') in
  String.length g1 >= 2 && g1.[0] = '\x1f' && g1.[1] = '\x8b'
