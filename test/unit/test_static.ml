(* Static. *)
open Static

let write_ file text = Out_channel.with_open_bin file (fun out -> output_string out text)

let rec remove_ file =
  match (Unix.lstat file).st_kind with
  | S_DIR -> Array.iter (fun name -> remove_ (Filename.concat file name)) (Sys.readdir file); Unix.rmdir file
  | _ -> Sys.remove file

let a_folder_ files use =
  let root = Filename.temp_dir "paw_static" "" in
  let put (name, text) =
    let file = Filename.concat root name in
    let dir = Filename.dirname file in
    if not (Sys.file_exists dir) then Unix.mkdir dir 0o755;
    write_ file text
  in
  Fun.protect ~finally:(fun () -> remove_ root) (fun () -> List.iter put files; use root)

(* as it leaves the server: status, headers, body; 0 for what is left to the next paw *)
let ask_ ?(meth = Http.GET) ?(headers = []) static path =
  let req = Http.make_request ~meth ~path ~headers () in
  let c = static (Conn.make req) in
  if not (Conn.answered c) then { Http.status = 0; headers = []; body = "" }
  else match Conn.stream c with
    | Some (File (path, content_type)) -> { status = 200; headers = [ ("streamed", path); ("content-type", content_type) ]; body = "" }
    | _ -> Responder.finalize ~req (Option.get (Conn.resp c))

let get_ name (resp : Http.response) = Headers.get resp.headers name
let status_ (resp : Http.response) = resp.status
let check = Hunt_unit.check

let%test "a path names a file, as it is written on the disk" =
  key "/" = Some "index.html" && key "/robots.txt" = Some "robots.txt" && key "/img/logo.svg" = Some "img/logo.svg"
  && key (Http.make_request ~meth:GET ~path:"//img/./logo.svg" ()).path = Some "img/logo.svg" && key "/a%20fox/gr%C3%BCn.svg" = Some "a fox/grün.svg"

let%test "no way leads out of the root" =
  let of_ path = key (Http.make_request ~meth:GET ~path ()).path in
  of_ "/../etc/passwd" = Some "etc/passwd" && of_ "/img/%2e%2e/../../etc/passwd" = Some "etc/passwd"
  && of_ "/..%2F..%2Fetc%2Fpasswd" = None && of_ "/img/..%2Flogo.svg" = None

let%test "a NUL ends no name, and a control byte is in none" =
  key "/robots.txt%00.png" = None && key "/robots.txt\000.png" = None && key "/img/\tlogo.svg" = None

let%test "what begins with a dot is for somebody else, but for the folder that has a standard" =
  List.for_all (fun path -> key path = None) [ "/.env"; "/.git/config"; "/img/.DS_Store"; "/%2eenv" ]
  && key "/.well-known/security.txt" = Some ".well-known/security.txt"

let%test_unit "the files of a folder" =
  a_folder_ [ ("index.html", "<h1>home</h1>"); ("img/logo.svg", "<svg/>"); ("docs.html", "docs"); ("blog/index.html", "blog") ] (fun root ->
      let static = make (Dir root) in
      let home = ask_ static "/" and logo = ask_ static "/img/logo.svg" in
      check "a page" (home.status = 200 && home.body = "<h1>home</h1>" && get_ "cache-control" home = Some "no-cache");
      check "a picture" (logo.body = "<svg/>" && get_ "content-type" logo = Some "image/svg+xml" && get_ "cache-control" logo = Some "public, max-age=3600");
      check "all else goes on" (List.for_all (fun path -> status_ (ask_ static path) = 0) [ "/nope.txt"; "/img"; "/docs"; "/blog" ]);
      check "and so does what is not to be read" (status_ (ask_ ~meth:POST static "/") = 0);
      check "as it is told" (get_ "cache-control" (ask_ (make ~cache_control:"max-age=60" (Dir root)) "/") = Some "max-age=60");
      let site = make ~site:true (Dir root) in
      check "a site has pages without their ending" ((ask_ site "/docs").body = "docs" && (ask_ site "/blog").body = "blog" && status_ (ask_ site "/none") = 0))

let%test_unit "no link leads out, and a name is spelt as on the disk" =
  a_folder_ [ ("robots.txt", "all"); ("img/logo.svg", "<svg/>") ] (fun root ->
      let static = make (Dir root) and link target name = Unix.symlink target (Filename.concat root name) in
      link "/etc/hosts" "escape";
      link "/etc" "etc";
      link "img" "pictures";
      check "out" (status_ (ask_ static "/escape") = 0 && status_ (ask_ static "/etc/hosts") = 0);
      check "within" (status_ (ask_ static "/pictures/logo.svg") = 200);
      check "in other letters"
        (List.for_all (fun path -> status_ (ask_ static path) = 0) [ "/ROBOTS.txt"; "/IMG/logo.svg"; "/Pictures/logo.svg"; "/pictures/Logo.svg" ]);
      Sys.remove (Filename.concat root "pictures");
      link "/etc" "pictures";
      check "a link that has been turned elsewhere" (status_ (ask_ static "/pictures/logo.svg") = 0 && status_ (ask_ static "/pictures/hosts") = 0))

let%test_unit "a file that changes is sent as it is now" =
  a_folder_ [ ("a.txt", "one") ] (fun root ->
      let static = make (Dir root) and file = Filename.concat root "a.txt" in
      let before = ask_ static "/a.txt" in
      check "the same as long as it is the same" (get_ "etag" before = get_ "etag" (ask_ static "/a.txt"));
      write_ file "two";
      let after = ask_ static "/a.txt" in
      check "changed" (after.body = "two" && get_ "etag" after <> get_ "etag" before);
      Sys.remove file;
      check "gone" (status_ (ask_ static "/a.txt") = 0))

let%test_unit "a client that has it already, and one that wants a part" =
  let large = String.init 1000 (fun i -> Char.chr (97 + (i mod 26))) in
  let all static =
    let ask ?meth headers = ask_ ?meth ~headers static "/a.bin" in
    let first = ask [] in
    let etag = Option.get (get_ "etag" first) in
    check "304" (status_ (ask [ ("If-None-Match", etag) ]) = 304 && status_ (ask [ ("If-None-Match", "\"other\"") ]) = 200);
    let part = ask [ ("Range", "bytes=26-35") ] in
    check "206" (part.status = 206 && part.body = "abcdefghij" && get_ "content-range" part = Some "bytes 26-35/1000" && get_ "content-length" part = Some "10");
    let head = ask ~meth:HEAD [ ("Range", "bytes=26-35") ] in
    check "HEAD" (head.status = 206 && head.body = "" && get_ "content-length" head = Some "10");
    let none = ask [ ("Range", "bytes=5000-6000") ] in
    check "416" (none.status = 416 && get_ "content-range" none = Some "bytes */1000");
    check "the rest of the same" (status_ (ask [ ("Range", "bytes=26-"); ("If-Range", etag) ]) = 206);
    check "all of another" ((ask [ ("Range", "bytes=26-"); ("If-Range", "\"other\"") ]).body = large)
  in
  a_folder_ [ ("a.bin", large) ] (fun root ->
      all (make (Dir root));
      let first = ask_ (make (Dir root)) "/a.bin" in
      let since = Option.get (get_ "last-modified" first) in
      check "304 by its date, though the disk knows it more precisely" (status_ (ask_ ~headers:[ ("If-Modified-Since", since) ] (make (Dir root)) "/a.bin") = 304));
  all (make (Embedded ("test", function "a.bin" -> Some large | _ -> None)));
  let empty = make (Embedded ("empty", function "e.css" -> Some "" | _ -> None)) in
  check "nothing at all" (status_ (ask_ empty "/e.css") = 200);
  List.iter (fun range -> check range (status_ (ask_ ~headers:[ ("Range", range) ] empty "/e.css") = 416)) [ "bytes=-5"; "bytes=0-9" ]

let%test_unit "a text is compressed once, for who can read it" =
  let text = String.concat "\n" (List.init 500 (Printf.sprintf "let a%d = 1;")) in
  let static = make (Embedded ("test", function "a.js" -> Some text | "a.png" -> Some text | _ -> None)) in
  let ask path encoding = ask_ ~headers:[ ("Accept-Encoding", encoding) ] static path in
  let plain = ask_ static "/a.js" and gzip = ask "/a.js" "gzip, br" in
  check "gzip" (get_ "content-encoding" gzip = Some "gzip" && Gzip.gunzip gzip.body = text && (ask "/a.js" "gzip").body == gzip.body);
  check "a cache knows" (get_ "vary" gzip = Some "Accept-Encoding" && get_ "vary" plain = Some "Accept-Encoding");
  check "what it has is as good" (status_ (ask_ ~headers:[ ("If-None-Match", Option.get (get_ "etag" gzip)) ] static "/a.js") = 304);
  check "a part is one of the whole" (get_ "content-encoding" (ask_ ~headers:[ ("Accept-Encoding", "gzip"); ("Range", "bytes=0-9") ] static "/a.js") = None);
  check "a picture is not" (get_ "content-encoding" (ask "/a.png" "gzip") = None)

let%test_unit "what has been compressed already is taken" =
  let text = String.make 3000 'x' in
  a_folder_ [ ("a.js", text); ("a.js.br", "BR"); ("a.js.gz", "GZ"); ("b.js", text); ("b.js.br", "OLD") ] (fun root ->
      Unix.utimes (Filename.concat root "b.js.br") 1000. 1000.;
      let static = make (Dir root) in
      let ask path encoding = let r = ask_ ~headers:[ ("Accept-Encoding", encoding) ] static path in (get_ "content-encoding" r, r.body) in
      check "br" (ask "/a.js" "gzip, deflate, br" = (Some "br", "BR"));
      check "gz" (ask "/a.js" "gzip" = (Some "gzip", "GZ"));
      check "neither" (ask "/a.js" "identity" = (None, text));
      check "not an older one" (fst (ask "/b.js" "br, gzip") = Some "gzip"))

let%test_unit "the longest unused make room" =
  let reads = ref 0 in
  let static = make ~cache:10_000 (Embedded ("test", fun name -> if Filename.check_suffix name ".bin" then (incr reads; Some (String.make 1000 'x')) else None)) in
  for i = 1 to 100 do ignore (ask_ static (Printf.sprintf "/%d.bin" i)) done;
  check "each was read once" (!reads = 100);
  ignore (ask_ static "/100.bin");
  check "the last is there" (!reads = 100);
  ignore (ask_ static "/1.bin");
  check "the first is not" (!reads = 101)

let%test_unit "a large one stays on the disk" =
  a_folder_ [ ("film.mp4", String.make (largest + 1) 'x') ] (fun root ->
      let r = ask_ (make (Dir root)) "/film.mp4" in
      check "it is streamed" (get_ "streamed" r = Some (Unix.realpath (Filename.concat root "film.mp4")) && get_ "content-type" r = Some "video/mp4"))

let%test_unit "domains ask at the same time" =
  a_folder_ (List.init 20 (fun i -> (Printf.sprintf "%d.txt" i, String.make 2000 (Char.chr (65 + i))))) (fun root ->
      let static = make ~cache:15_000 (Dir root) in
      let one () =
        List.for_all (fun k ->
            let i = k mod 20 in
            Gzip.gunzip (ask_ ~headers:[ ("Accept-Encoding", "gzip") ] static (Printf.sprintf "/%d.txt" i)).body = String.make 2000 (Char.chr (65 + i)))
          (List.init 200 Fun.id)
      in
      check "each gets its file" (List.for_all Domain.join (List.init 3 (fun _ -> Domain.spawn one))))
