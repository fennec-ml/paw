(* Static. *)
open Static
module H = Http
module Sem = Http_semantics

let req_ ?(meth = H.GET) ?(headers = []) path = H.make_request ~meth ~path ~headers ()
let status_of_ = function Some (r : H.response) -> r.H.status | None -> 0
let body_of_ = function Some (r : H.response) -> r.H.body | None -> ""
let hdr_ r k = match r with Some (resp : H.response) -> Sem.header resp.H.headers k | None -> None

let write_ path contents =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc

let rec mkdir_p_ d =
  if not (Sys.file_exists d) then (
    mkdir_p_ (Filename.dirname d);
    try Unix.mkdir d 0o755 with _ -> ())

let%test "a path names a file, as it is written on the disk" =
  let of_ path = key (req_ path).H.path in
  of_ "/" = Some "index.html" && of_ "/robots.txt" = Some "robots.txt" && of_ "/img/logo.svg" = Some "img/logo.svg"
  && of_ "//img/./logo.svg" = Some "img/logo.svg" && of_ "/a%20fox/gr%C3%BCn.svg" = Some "a fox/grün.svg"
let%test "no way leads out of the root" =
  let of_ path = key (req_ path).H.path in
  of_ "/../etc/passwd" = Some "etc/passwd" && of_ "/img/%2e%2e/../../etc/passwd" = Some "etc/passwd"
  && of_ "/..%2F..%2Fetc%2Fpasswd" = None && of_ "/img/..%2Flogo.svg" = None
let%test "a NUL ends no name, and a control byte is in none" =
  let of_ path = key (req_ path).H.path in
  of_ "/robots.txt%00.png" = None && of_ "/robots.txt\000.png" = None && of_ "/img/\tlogo.svg" = None

let%test "cache-control html -> no-cache" = default_cache_control "text/html; charset=utf-8" = "no-cache"
let%test "cache-control js -> public max-age" = default_cache_control "application/javascript" = "public, max-age=3600"
let%test "cache-control css -> public max-age" = default_cache_control "text/css" = "public, max-age=3600"

let%test_unit "Dir: happy path" =
  let root = Filename.temp_file "paw_static" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  write_ (Filename.concat root "index.html") "<h1>home</h1>";
  write_ (Filename.concat root "robots.txt") "User-agent: *\n";
  mkdir_p_ (Filename.concat root "img");
  write_ (Filename.concat root "img/logo.svg") "<svg/>";
  write_ (Filename.concat root "big.bin") (String.make 1000 'X');
  (try Unix.symlink "/etc/hosts" (Filename.concat root "escape") with _ -> ());
  let src = Dir root in
  let serve r = respond src r in
  let check = Hunt_unit.check in
  check "index served" (status_of_ (serve (req_ "/")) = 200);
  check "index body" (body_of_ (serve (req_ "/")) = "<h1>home</h1>");
  check "robots served" (status_of_ (serve (req_ "/robots.txt")) = 200);
  check "nested svg" (status_of_ (serve (req_ "/img/logo.svg")) = 200);
  check "svg mime" (hdr_ (serve (req_ "/img/logo.svg")) "content-type" = Some "image/svg+xml");
  check "missing -> None (404 fallthrough)" (status_of_ (serve (req_ "/nope.txt")) = 0);
  (* cleanup *)
  (try Sys.remove (Filename.concat root "escape") with _ -> ());
  List.iter (fun f -> try Sys.remove (Filename.concat root f) with _ -> ())
    [ "index.html"; "robots.txt"; "img/logo.svg"; "big.bin" ];
  (try Unix.rmdir (Filename.concat root "img") with _ -> ());
  (try Unix.rmdir root with _ -> ())

let%test_unit "Dir: traversal & symlink escape" =
  let root = Filename.temp_file "paw_static" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  write_ (Filename.concat root "robots.txt") "User-agent: *\n";
  mkdir_p_ (Filename.concat root "img");
  write_ (Filename.concat root "img/logo.svg") "<svg/>";
  (try Unix.symlink "/etc/hosts" (Filename.concat root "escape") with _ -> ());
  let src = Dir root in
  let serve r = respond src r in
  Unix.symlink "img" (Filename.concat root "pictures");
  Hunt_unit.check "symlink escape not served" (status_of_ (serve (req_ "/escape")) <> 200);
  Hunt_unit.check "a link that stays below the root is" (status_of_ (serve (req_ "/pictures/logo.svg")) = 200);
  Hunt_unit.check "a name in other letters is another name"
    (List.for_all (fun path -> status_of_ (serve (req_ path)) = 0) [ "/ROBOTS.txt"; "/IMG/logo.svg"; "/Pictures/logo.svg"; "/pictures/Logo.svg" ]);
  (* cleanup *)
  List.iter (fun link -> try Sys.remove (Filename.concat root link) with _ -> ()) [ "escape"; "pictures" ];
  List.iter (fun f -> try Sys.remove (Filename.concat root f) with _ -> ())
    [ "robots.txt"; "img/logo.svg" ];
  (try Unix.rmdir (Filename.concat root "img") with _ -> ());
  (try Unix.rmdir root with _ -> ())

let%test_unit "Dir: conditional & range" =
  let root = Filename.temp_file "paw_static" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  write_ (Filename.concat root "robots.txt") "User-agent: *\n";
  write_ (Filename.concat root "big.bin") (String.make 1000 'X');
  let src = Dir root in
  let serve r = respond src r in
  let check = Hunt_unit.check in
  let etag = match hdr_ (serve (req_ "/robots.txt")) "etag" with Some e -> e | None -> "" in
  check "has etag" (etag <> "");
  check "If-None-Match -> 304"
    (status_of_ (serve (req_ ~headers:[ ("If-None-Match", etag) ] "/robots.txt")) = 304);
  check "Range -> 206"
    (status_of_ (serve (req_ ~headers:[ ("Range", "bytes=0-9") ] "/big.bin")) = 206);
  check "Range body length"
    (String.length (body_of_ (serve (req_ ~headers:[ ("Range", "bytes=0-9") ] "/big.bin"))) = 10);
  check "Range content-range"
    (hdr_ (serve (req_ ~headers:[ ("Range", "bytes=0-9") ] "/big.bin")) "content-range"
     = Some "bytes 0-9/1000");
  check "unsatisfiable Range -> 416"
    (status_of_ (serve (req_ ~headers:[ ("Range", "bytes=5000-6000") ] "/big.bin")) = 416);
  check "HEAD range empty body"
    (String.length (body_of_ (serve (req_ ~meth:H.HEAD ~headers:[ ("Range", "bytes=0-9") ] "/big.bin"))) = 0);
  (* cleanup *)
  List.iter (fun f -> try Sys.remove (Filename.concat root f) with _ -> ())
    [ "robots.txt"; "big.bin" ];
  (try Unix.rmdir root with _ -> ())

let%test_unit "Dir: caching (mtime reuse)" =
  let root = Filename.temp_file "paw_static" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  write_ (Filename.concat root "big.bin") (String.make 1000 'X');
  let src = Dir root in
  let serve r = respond src r in
  let e1 = hdr_ (serve (req_ "/big.bin")) "etag" in
  let e2 = hdr_ (serve (req_ "/big.bin")) "etag" in
  Hunt_unit.check "stable etag across reads" (e1 = e2);
  (try Sys.remove (Filename.concat root "big.bin") with _ -> ());
  (try Unix.rmdir root with _ -> ())

let _big_html = H.html (String.make 2000 'a')

let%test "gzip content-encoding" =
  let gz = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("Accept-Encoding", "gzip") ] "/") _big_html in
  Sem.header gz.H.headers "content-encoding" = Some "gzip"

let%test "gzip vary set" =
  let gz = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("Accept-Encoding", "gzip") ] "/") _big_html in
  Sem.header gz.H.headers "vary" = Some "Accept-Encoding"

let%test "gzip body smaller" =
  let gz = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("Accept-Encoding", "gzip") ] "/") _big_html in
  String.length gz.H.body < 2000

let%test "identity (no encoding header)" =
  let id = Responder.finalize ~now:0.0 ~req:(req_ "/") _big_html in
  Sem.header id.H.headers "content-encoding" = None

let%test "tiny body not compressed" =
  let tiny = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("Accept-Encoding", "gzip") ] "/") (H.html "hi") in
  Sem.header tiny.H.headers "content-encoding" = None

let%test "png not compressed" =
  let png = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("Accept-Encoding", "gzip") ] "/")
      (H.respond ~content_type:"image/png" (String.make 2000 'x')) in
  Sem.header png.H.headers "content-encoding" = None

let%test "finalize conditional 304" =
  let id = Responder.finalize ~now:0.0 ~req:(req_ "/") _big_html in
  let etag2 = match Sem.header id.H.headers "etag" with Some e -> e | None -> "" in
  let cond = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("If-None-Match", etag2) ] "/") _big_html in
  cond.H.status = 304

let%test "304 has empty body" =
  let id = Responder.finalize ~now:0.0 ~req:(req_ "/") _big_html in
  let etag2 = match Sem.header id.H.headers "etag" with Some e -> e | None -> "" in
  let cond = Responder.finalize ~now:0.0 ~req:(req_ ~headers:[ ("If-None-Match", etag2) ] "/") _big_html in
  cond.H.body = ""

let%test "HEAD empty body" =
  let head = Responder.finalize ~now:0.0 ~req:(req_ ~meth:H.HEAD "/") _big_html in
  head.H.body = ""

let%test "HEAD has content-length" =
  let head = Responder.finalize ~now:0.0 ~req:(req_ ~meth:H.HEAD "/") _big_html in
  Sem.header head.H.headers "content-length" <> None

let _emb_table =
  [ ("index.html", "<h1>baked</h1>"); ("robots.txt", "User-agent: *\nDisallow: /\n");
    ("app.js", String.make 2000 'j') ]
let _emb = Embedded ("test_standalone", fun k -> List.assoc_opt k _emb_table)
let _eserve r = respond _emb r

let%test "embedded index served" = status_of_ (_eserve (req_ "/")) = 200
let%test "embedded index body" = body_of_ (_eserve (req_ "/")) = "<h1>baked</h1>"
let%test "embedded mime" = hdr_ (_eserve (req_ "/")) "content-type" = Some "text/html; charset=utf-8"
let%test "embedded js served" = status_of_ (_eserve (req_ "/app.js")) = 200
let%test "embedded missing -> None" = status_of_ (_eserve (req_ "/nope.js")) = 0
let%test "embedded: what no file can be called is for the next paw" =
  List.for_all (fun path -> status_of_ (_eserve (req_ path)) = 0) [ "/../etc/passwd"; "/..%2Findex.html"; "/index.html%00" ]
let%test "html default -> no-cache" = hdr_ (_eserve (req_ "/")) "cache-control" = Some "no-cache"
let%test "js default -> public max-age" = hdr_ (_eserve (req_ "/app.js")) "cache-control" = Some "public, max-age=3600"
let%test "explicit cache-control overrides html" =
  hdr_ (respond ~cache_control:"max-age=60" _emb (req_ "/")) "cache-control" = Some "max-age=60"

let%test_unit "embedded etag + conditional" =
  let eetag = match hdr_ (_eserve (req_ "/robots.txt")) "etag" with Some e -> e | None -> "" in
  Hunt_unit.check "embedded has etag" (eetag <> "");
  Hunt_unit.check "embedded If-None-Match -> 304"
    (status_of_ (_eserve (req_ ~headers:[ ("If-None-Match", eetag) ] "/robots.txt")) = 304)

let%test "embedded Range -> 206" =
  status_of_ (_eserve (req_ ~headers:[ ("Range", "bytes=0-9") ] "/app.js")) = 206

let%test "bundle A serves its own bytes" =
  let a = Embedded ("bundle_a_st", fun k -> if k = "x.txt" then Some "AAAA" else None) in
  body_of_ (respond a (req_ "/x.txt")) = "AAAA"

let%test "bundle B serves its own bytes (no collision)" =
  let _a = Embedded ("bundle_a_st", fun k -> if k = "x.txt" then Some "AAAA" else None) in
  let b = Embedded ("bundle_b_st", fun k -> if k = "x.txt" then Some "BBBB" else None) in
  ignore (respond _a (req_ "/x.txt"));
  body_of_ (respond b (req_ "/x.txt")) = "BBBB"

let%test "bundle A unchanged after B served" =
  let a = Embedded ("bundle_a_st2", fun k -> if k = "x.txt" then Some "AAAA" else None) in
  let b = Embedded ("bundle_b_st2", fun k -> if k = "x.txt" then Some "BBBB" else None) in
  ignore (respond a (req_ "/x.txt"));
  ignore (respond b (req_ "/x.txt"));
  body_of_ (respond a (req_ "/x.txt")) = "AAAA"

let _empty_emb = Embedded ("empty_st", fun k -> if k = "e.css" then Some "" else None)

let%test "empty asset served (200)" = status_of_ (respond _empty_emb (req_ "/e.css")) = 200
let%test "suffix Range on empty asset -> 416 (no crash)" =
  status_of_ (respond _empty_emb (req_ ~headers:[ ("Range", "bytes=-5") ] "/e.css")) = 416
let%test "0- Range on empty asset -> 416 (no crash)" =
  status_of_ (respond _empty_emb (req_ ~headers:[ ("Range", "bytes=0-9") ] "/e.css")) = 416
