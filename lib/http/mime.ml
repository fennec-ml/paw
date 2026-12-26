(* Map a filename to its MIME content-type. Pure, Stdlib only. Covers the web
   asset types a static server serves; unknown extensions fall back to
   application/octet-stream. The [compressible] predicate tells the response layer
   which types are worth gzip'ing (text-ish) vs already-compressed (media/fonts).*)

let lower_ext (path : string) : string =
  match Filename.extension path with
  | "" -> ""
  | e -> String.lowercase_ascii (String.sub e 1 (String.length e - 1))

(* extension (no dot) -> content-type. charset added for text types. *)
let types =
  [ (* text / markup *)
    ("html", "text/html; charset=utf-8");
    ("htm", "text/html; charset=utf-8");
    ("css", "text/css; charset=utf-8");
    ("js", "text/javascript; charset=utf-8");
    ("mjs", "text/javascript; charset=utf-8");
    ("cjs", "text/javascript; charset=utf-8");
    ("json", "application/json; charset=utf-8");
    ("map", "application/json; charset=utf-8");
    ("xml", "application/xml; charset=utf-8");
    ("txt", "text/plain; charset=utf-8");
    ("md", "text/markdown; charset=utf-8");
    ("csv", "text/csv; charset=utf-8");
    ("svg", "image/svg+xml");
    ("jsonl", "application/x-ndjson");
    ("ndjson", "application/x-ndjson");
    ("yaml", "application/yaml");
    ("yml", "application/yaml");
    ("rss", "application/rss+xml; charset=utf-8");
    ("atom", "application/atom+xml; charset=utf-8");
    ("ics", "text/calendar; charset=utf-8");
    ("vcf", "text/vcard; charset=utf-8");
    ("webmanifest", "application/manifest+json; charset=utf-8");
    ("wasm", "application/wasm");
    (* images *)
    ("png", "image/png");
    ("jpg", "image/jpeg");
    ("jpeg", "image/jpeg");
    ("gif", "image/gif");
    ("webp", "image/webp");
    ("avif", "image/avif");
    ("ico", "image/x-icon");
    ("jxl", "image/jxl");
    ("heic", "image/heic");
    ("tif", "image/tiff");
    ("tiff", "image/tiff");
    ("bmp", "image/bmp");
    (* fonts *)
    ("woff", "font/woff");
    ("woff2", "font/woff2");
    ("ttf", "font/ttf");
    ("otf", "font/otf");
    ("eot", "application/vnd.ms-fontobject");
    (* media *)
    ("mp4", "video/mp4");
    ("webm", "video/webm");
    ("ogg", "audio/ogg");
    ("mp3", "audio/mpeg");
    ("wav", "audio/wav");
    ("m4a", "audio/mp4");
    ("aac", "audio/aac");
    ("flac", "audio/flac");
    ("opus", "audio/ogg");
    ("mov", "video/quicktime");
    ("m4v", "video/mp4");
    ("ogv", "video/ogg");
    ("mkv", "video/x-matroska");
    ("m3u8", "application/vnd.apple.mpegurl");
    ("ts", "video/mp2t");
    ("vtt", "text/vtt; charset=utf-8");
    (* misc *)
    ("pdf", "application/pdf");
    ("zip", "application/zip");
    ("gz", "application/gzip");
    ("tar", "application/x-tar");
    ("7z", "application/x-7z-compressed");
    ("epub", "application/epub+zip");
    ("rtf", "application/rtf");
    ("doc", "application/msword");
    ("xls", "application/vnd.ms-excel");
    ("ppt", "application/vnd.ms-powerpoint");
    ("docx", "application/vnd.openxmlformats-officedocument.wordprocessingml.document");
    ("xlsx", "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet");
    ("pptx", "application/vnd.openxmlformats-officedocument.presentationml.presentation");
    ("odt", "application/vnd.oasis.opendocument.text");
    ("ods", "application/vnd.oasis.opendocument.spreadsheet") ]

(* never written to again, so all domains can read it *)
let table = Hashtbl.of_seq (List.to_seq types)

let of_path (path : string) : string =
  match Hashtbl.find_opt table (lower_ext path) with
  | Some ct -> ct
  | None -> "application/octet-stream"

let%test "html" = of_path "index.html" = "text/html; charset=utf-8"
let%test "css path" = of_path "/a/b/app.css" = "text/css; charset=utf-8"
let%test "js"   = of_path "main.js" = "text/javascript; charset=utf-8"
let%test "mjs"  = of_path "m.mjs" = "text/javascript; charset=utf-8"
let%test "css"  = of_path "style.css" = "text/css; charset=utf-8"
let%test "json" = of_path "data.json" = "application/json; charset=utf-8"
let%test "svg"  = of_path "logo.svg" = "image/svg+xml"
let%test "png"  = of_path "logo.png" = "image/png"
let%test "woff2" = of_path "font.woff2" = "font/woff2"
let%test "wasm" = of_path "m.wasm" = "application/wasm"
let%test "uppercase ext" = of_path "IMG.PNG" = "image/png"
let%test "mixed case" = of_path "Style.Css" = "text/css; charset=utf-8"
let%test "multi-dot uses last" = of_path "app.min.js" = "text/javascript; charset=utf-8"
let%test "unknown ext" = of_path "data.xyz" = "application/octet-stream"
let%test "no ext" = of_path "Makefile" = "application/octet-stream"
let%test "dotfile no ext" = of_path ".gitignore" = "application/octet-stream"
let%test "trailing dot" = of_path "x." = "application/octet-stream"
let%test "case insensitive" = of_path "FILE.HTML" = "text/html; charset=utf-8"

let beginnings = [ "text/" ]
let endings = [ "+json"; "+xml"; "/json"; "/xml"; "/javascript"; "/x-javascript"; "/x-ndjson"; "/yaml"; "/vnd.apple.mpegurl"; "/rtf"; "/x-tar"; "/wasm"; "/ttf"; "/otf"; "/bmp" ]

(* Texts and what is like them. Pictures, films and woff2 are compressed already. *)
let compressible content_type =
  let until = match String.index_opt content_type ';' with Some i -> i | None -> String.length content_type in
  let rec trim i = if i > 0 && content_type.[i - 1] = ' ' then trim (i - 1) else i in
  let until = trim until in
  let has part at =
    let n = String.length part in
    let rec same i = i = n || (Char.lowercase_ascii content_type.[at + i] = part.[i] && same (i + 1)) in
    at >= 0 && at + n <= until && same 0
  in
  List.exists (fun part -> has part 0) beginnings || List.exists (fun part -> has part (until - String.length part)) endings

let%test "text/html compressible" = compressible "text/html; charset=utf-8"
let%test "text/plain compressible" = compressible "text/plain"
let%test "application/json compressible" = compressible "application/json"
let%test "json w/ charset compressible" = compressible "application/json; charset=utf-8"
let%test "image/svg+xml compressible" = compressible "image/svg+xml"
let%test "wasm compressible" = compressible "application/wasm"
let%test "javascript compressible" = compressible "application/javascript"
let%test "NOT image/png" = not (compressible "image/png")
let%test "NOT image/jpeg" = not (compressible "image/jpeg")
let%test "NOT font/woff2" = not (compressible "font/woff2")
let%test "NOT video/mp4" = not (compressible "video/mp4")
let%test "NOT octet-stream" = not (compressible "application/octet-stream")
let%test "compressible case-insensitive" = compressible "TEXT/HTML"
let%test "compressible ws tolerant" = compressible "  application/json ; charset=utf-8"
