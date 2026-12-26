(* Files of a folder, or of the program itself. *)

module Sem = Http_semantics

type source = Dir of string | Embedded of string * (string -> string option)

(* The steps of a path are gone by now, but a name in it may still be one behind its escapes ("..%2F..%2Fetc"), or have a NUL, where
   open() would end it. No file here is named so. One that begins with a dot is there for somebody else (.git, .env), but for the
   folder that a standard has (RFC 8615). Whether a file is below the root, and not only seems to be, is for [is_below]. *)
let key path =
  let names_a_file name =
    Path.is_name name
    && (not (String.exists (fun c -> c = '/' || Char.code c < 0x20 || Char.code c = 0x7f) name))
    && (name.[0] <> '.' || name = ".well-known")
  in
  match Path.names path with
  | [] -> Some "index.html"
  | names -> if List.for_all names_a_file names then Some (String.concat "/" names) else None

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

(* what is kept of a file *)

(* one that was changed is not the same in one of these *)
type stamp = { dev : int; ino : int; size : int; mtime : float; ctime : float }

let is_same a b = a.ino = b.ino && a.mtime = b.mtime && a.size = b.size && a.ctime = b.ctime && a.dev = b.dev

type body =
  | Here of string
  | On_disk of string  (* too large to be kept: where it is *)

type entry = {
  body : body;
  stamp : stamp option; (* none: it is part of the program *)
  content_type : string;
  etag : string;
  last_modified : string;
  brotli : string option;
  gzip : string option Atomic.t; (* made for the first who asks for it *)
  can_gzip : bool;
  mutable used : int; (* the last time, in seconds *)
}

let largest = 1024 * 1024

module Names = Map.Make (String)

(* All domains read it without a lock. Who has read a file puts it there; when two do at once, both have the same. *)
type cache = { entries : entry Names.t Atomic.t; bytes : int Atomic.t; at_most : int }

let size entry =
  let of_ = Option.fold ~none:0 ~some:String.length in
  (match entry.body with Here bytes -> String.length bytes | On_disk _ -> 0) + of_ entry.brotli + of_ (Atomic.get entry.gzip) + 200

let rec change cache f =
  let before = Atomic.get cache.entries in
  let after = f before in
  if Atomic.compare_and_set cache.entries before after then
    Atomic.set cache.bytes (Names.fold (fun _ entry sum -> sum + size entry) after 0)
  else change cache f

(* the longest unused go first, and a quarter at once, so that this does not happen for each file *)
let make_room cache =
  if Atomic.get cache.bytes > cache.at_most then
    change cache (fun entries ->
        let oldest = List.sort (fun (_, a) (_, b) -> compare a.used b.used) (Names.bindings entries) in
        let rec drop bytes = function
          | (_, entry) :: rest when bytes > cache.at_most / 4 * 3 -> drop (bytes - size entry) rest
          | rest -> Names.of_list rest
        in
        drop (List.fold_left (fun sum (_, entry) -> sum + size entry) 0 oldest) oldest)

let keep cache key entry = change cache (Names.add key entry); make_room cache

let gzip_of cache entry bytes =
  match Atomic.get entry.gzip with
  | Some _ as gzip -> gzip
  | None ->
    let gzip = Gzip.smallest bytes in
    Atomic.set entry.gzip (Some gzip);
    ignore (Atomic.fetch_and_add cache.bytes (String.length gzip));
    make_room cache;
    Some gzip

(* where they come from *)

(* Some disks find a name in other letters, too (on a Mac /PRIVATE is /private), where a rule by path sees another one, and Linux
   finds nothing. So the name has to be the one on the disk. [realpath] says that one, but leads through links: the name of a link is
   looked up in the directory where it lies. *)
let is_spelt_so ~root ~real key =
  let rec below dir = function
    | [] -> true
    | name :: rest ->
      let file = Filename.concat dir name in
      let real = Unix.realpath file in
      (real = file || ((Unix.lstat file).st_kind = S_LNK && Array.mem name (Sys.readdir dir))) && below real rest
  in
  real = Filename.concat root key || below root (String.split_on_char '/' key)

(* a link may lead out of the folder *)
let is_below ~root real = String.starts_with ~prefix:(if String.ends_with ~suffix:"/" root then root else root ^ "/") real

let entry ?stamp ?brotli ?gzip ~key body ~etag =
  let content_type = Mime.of_path key in
  let can_gzip = match body with Here bytes -> gzip <> None || (Mime.compressible content_type && String.length bytes >= Responder.worthwhile) | On_disk _ -> false in
  { body; stamp; content_type; etag; last_modified = Option.fold stamp ~none:"" ~some:(fun stamp -> Http_date.format stamp.mtime); brotli;
    gzip = Atomic.make gzip; can_gzip; used = max_int }

let etag_of bytes = Printf.sprintf "\"%s\"" (Digest.to_hex (Digest.string bytes))

let read file = In_channel.with_open_bin file In_channel.input_all

(* One that was made of it beside it, by whoever builds the site. It has to be the newer one. *)
let beside file ending ~stamp =
  match Unix.stat (file ^ ending) with
  | { st_kind = S_REG; st_mtime; _ } when st_mtime >= Float.floor stamp.mtime -> Some (read (file ^ ending))
  | _ | (exception Unix.Unix_error _) -> None

let stamp_of (stat : Unix.stats) = { dev = stat.st_dev; ino = stat.st_ino; size = stat.st_size; mtime = stat.st_mtime; ctime = stat.st_ctime }

(* It is looked at once for each request, which costs a microsecond or two, and read only when it has changed. *)
let from_disk cache root key =
  let file = Filename.concat root key in
  match Unix.stat file with
  | exception Unix.Unix_error _ -> None
  | { st_kind = S_REG; _ } as stat -> (
    let stamp = stamp_of stat in
    match Names.find_opt key (Atomic.get cache.entries) with
    | (Some { stamp = Some before; _ } as entry) when is_same before stamp -> entry
    | _ -> (
      match
        let root = Unix.realpath root and real = Unix.realpath file in
        if not (is_below ~root real && is_spelt_so ~root ~real key) then None
        else if stamp.size > largest then Some (entry ~stamp ~key (On_disk real) ~etag:"")
        else
          let bytes = read real in
          Some (entry ~stamp ?brotli:(beside real ".br" ~stamp) ?gzip:(beside real ".gz" ~stamp) ~key (Here bytes) ~etag:(etag_of bytes))
      with
      | Some entry -> keep cache key entry; Some entry
      | None -> None
      | exception (Unix.Unix_error _ | Sys_error _) -> None))
  | _ -> None

let from_program cache lookup key =
  match Names.find_opt key (Atomic.get cache.entries) with
  | Some _ as entry -> entry
  | None ->
    Option.map
      (fun bytes ->
        let entry = entry ?brotli:(lookup (key ^ ".br")) ?gzip:(lookup (key ^ ".gz")) ~key (Here bytes) ~etag:(etag_of bytes) in
        keep cache key entry;
        entry)
      (lookup key)

(* the answer *)

(* A page names the files that belong to it, so it is asked for each time, which is a 304 as long as it is the same. *)
let default_cache_control content_type = if String.starts_with ~prefix:"text/html" content_type then "no-cache" else "public, max-age=3600"

let answer cache cache_control entry c =
  let req = Conn.req c in
  let cache_control = match cache_control with Some said -> said | None -> default_cache_control entry.content_type in
  let now = int_of_float (Conn.started_at c) in
  if entry.used <> now then entry.used <- now;
  match entry.body with
  | On_disk path -> Conn.send_file (Conn.set_header c "cache-control" cache_control) ~content_type:entry.content_type ~path ()
  | Here bytes -> (
    let mtime = Option.map (fun stamp -> stamp.mtime) entry.stamp in
    let answer ?(etag = entry.etag) ?(more = []) status body =
      let headers = ("etag", etag) :: ("cache-control", cache_control) :: ("accept-ranges", "bytes") :: more in
      let headers = if entry.last_modified = "" then headers else ("last-modified", entry.last_modified) :: headers in
      let headers = if entry.can_gzip || entry.brotli <> None then ("vary", "Accept-Encoding") :: headers else headers in
      Conn.respond c (Http.respond ~status ~headers ~content_type:entry.content_type body)
    in
    let length = String.length bytes in
    match Sem.portion ~etag:(Some entry.etag) ~mtime ~length req.headers with
    | `Not_modified -> answer 304 ""
    | `Unsatisfiable -> answer 416 "" ~more:[ ("content-range", Printf.sprintf "bytes */%d" length) ]
    | `Part { first; last } ->
      answer 206 (String.sub bytes first (last - first + 1)) ~more:[ ("content-range", Printf.sprintf "bytes %d-%d/%d" first last length) ]
    | `Whole -> (
      let available = (if entry.brotli <> None then [ Sem.Brotli ] else []) @ if entry.can_gzip then [ Sem.Gzip ] else [] in
      let encoding = if available = [] then Sem.Identity else Sem.negotiate_encoding ~accept:(Headers.get req.headers "accept-encoding") ~available () in
      let encoded = match encoding with Brotli -> entry.brotli | Gzip -> gzip_of cache entry bytes | Identity | Deflate -> None in
      match encoded with
      | Some body -> answer 200 body ~etag:(Sem.weak entry.etag) ~more:[ ("content-encoding", Sem.encoding_token encoding) ]
      | None -> answer 200 bytes))

let make ?cache_control ?(site = false) ?(cache = 64 * 1024 * 1024) source =
  let cache = { entries = Atomic.make Names.empty; bytes = Atomic.make 0; at_most = cache } in
  let find = match source with Dir root -> from_disk cache root | Embedded (_, lookup) -> from_program cache lookup in
  let find key =
    match find key with
    | None when site -> ( match find (key ^ ".html") with None -> find (key ^ "/index.html") | entry -> entry)
    | entry -> entry
  in
  fun c ->
    match Conn.meth c with
    | GET | HEAD -> (
      match Option.bind (key (Conn.path c)) find with Some entry -> Conn.enter c (answer cache cache_control entry) | None -> c)
    | _ -> c

let%fixture write file text = Out_channel.with_open_bin file (fun out -> output_string out text)

let%fixture rec remove file =
  match (Unix.lstat file).st_kind with
  | S_DIR -> Array.iter (fun name -> remove (Filename.concat file name)) (Sys.readdir file); Unix.rmdir file
  | _ -> Sys.remove file

let%fixture a_folder files use =
  let root = Filename.temp_dir "paw_static" "" in
  let put (name, text) =
    let file = Filename.concat root name in
    let dir = Filename.dirname file in
    if not (Sys.file_exists dir) then Unix.mkdir dir 0o755;
    write file text
  in
  Fun.protect ~finally:(fun () -> remove root) (fun () -> List.iter put files; use root)

(* as it leaves the server: status, headers, body; 0 for what is left to the next paw *)
let%fixture ask_ ?(meth = Http.GET) ?(headers = []) static path =
  let req = Http.make_request ~meth ~path ~headers () in
  let c = static (Conn.make req) in
  if not (Conn.answered c) then { Http.status = 0; headers = []; body = "" }
  else match Conn.stream c with
    | Some (File (path, content_type)) -> { status = 200; headers = [ ("streamed", path); ("content-type", content_type) ]; body = "" }
    | _ -> Responder.finalize ~req (Option.get (Conn.resp c))

let%fixture get name (resp : Http.response) = Headers.get resp.headers name
let%fixture status_ (resp : Http.response) = resp.status
let%fixture check = Hunt_unit.check

let%test_unit "the files of a folder" =
  a_folder [ ("index.html", "<h1>home</h1>"); ("img/logo.svg", "<svg/>"); ("docs.html", "docs"); ("blog/index.html", "blog") ] (fun root ->
      let static = make (Dir root) in
      let home = ask_ static "/" and logo = ask_ static "/img/logo.svg" in
      check "a page" (home.status = 200 && home.body = "<h1>home</h1>" && get "cache-control" home = Some "no-cache");
      check "a picture" (logo.body = "<svg/>" && get "content-type" logo = Some "image/svg+xml" && get "cache-control" logo = Some "public, max-age=3600");
      check "all else goes on" (List.for_all (fun path -> status_ (ask_ static path) = 0) [ "/nope.txt"; "/img"; "/docs"; "/blog" ]);
      check "and so does what is not to be read" (status_ (ask_ ~meth:POST static "/") = 0);
      check "as it is told" (get "cache-control" (ask_ (make ~cache_control:"max-age=60" (Dir root)) "/") = Some "max-age=60");
      let site = make ~site:true (Dir root) in
      check "a site has pages without their ending" ((ask_ site "/docs").body = "docs" && (ask_ site "/blog").body = "blog" && status_ (ask_ site "/none") = 0))

let%test_unit "no link leads out, and a name is spelt as on the disk" =
  a_folder [ ("robots.txt", "all"); ("img/logo.svg", "<svg/>") ] (fun root ->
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
  a_folder [ ("a.txt", "one") ] (fun root ->
      let static = make (Dir root) and file = Filename.concat root "a.txt" in
      let before = ask_ static "/a.txt" in
      check "the same as long as it is the same" (get "etag" before = get "etag" (ask_ static "/a.txt"));
      write file "two";
      let after = ask_ static "/a.txt" in
      check "changed" (after.body = "two" && get "etag" after <> get "etag" before);
      Sys.remove file;
      check "gone" (status_ (ask_ static "/a.txt") = 0))

let%test_unit "a client that has it already, and one that wants a part" =
  let large = String.init 1000 (fun i -> Char.chr (97 + (i mod 26))) in
  let all static =
    let ask ?meth headers = ask_ ?meth ~headers static "/a.bin" in
    let first = ask [] in
    let etag = Option.get (get "etag" first) in
    check "304" (status_ (ask [ ("If-None-Match", etag) ]) = 304 && status_ (ask [ ("If-None-Match", "\"other\"") ]) = 200);
    let part = ask [ ("Range", "bytes=26-35") ] in
    check "206" (part.status = 206 && part.body = "abcdefghij" && get "content-range" part = Some "bytes 26-35/1000" && get "content-length" part = Some "10");
    let head = ask ~meth:HEAD [ ("Range", "bytes=26-35") ] in
    check "HEAD" (head.status = 206 && head.body = "" && get "content-length" head = Some "10");
    let none = ask [ ("Range", "bytes=5000-6000") ] in
    check "416" (none.status = 416 && get "content-range" none = Some "bytes */1000");
    check "the rest of the same" (status_ (ask [ ("Range", "bytes=26-"); ("If-Range", etag) ]) = 206);
    check "all of another" ((ask [ ("Range", "bytes=26-"); ("If-Range", "\"other\"") ]).body = large)
  in
  a_folder [ ("a.bin", large) ] (fun root ->
      all (make (Dir root));
      let first = ask_ (make (Dir root)) "/a.bin" in
      let since = Option.get (get "last-modified" first) in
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
  check "gzip" (get "content-encoding" gzip = Some "gzip" && Gzip.gunzip gzip.body = text && (ask "/a.js" "gzip").body == gzip.body);
  check "a cache knows" (get "vary" gzip = Some "Accept-Encoding" && get "vary" plain = Some "Accept-Encoding");
  check "what it has is as good" (status_ (ask_ ~headers:[ ("If-None-Match", Option.get (get "etag" gzip)) ] static "/a.js") = 304);
  check "a part is one of the whole" (get "content-encoding" (ask_ ~headers:[ ("Accept-Encoding", "gzip"); ("Range", "bytes=0-9") ] static "/a.js") = None);
  check "a picture is not" (get "content-encoding" (ask "/a.png" "gzip") = None)

let%test_unit "what has been compressed already is taken" =
  let text = String.make 3000 'x' in
  a_folder [ ("a.js", text); ("a.js.br", "BR"); ("a.js.gz", "GZ"); ("b.js", text); ("b.js.br", "OLD") ] (fun root ->
      Unix.utimes (Filename.concat root "b.js.br") 1000. 1000.;
      let static = make (Dir root) in
      let ask path encoding = let r = ask_ ~headers:[ ("Accept-Encoding", encoding) ] static path in (get "content-encoding" r, r.body) in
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
  a_folder [ ("film.mp4", String.make (largest + 1) 'x') ] (fun root ->
      let r = ask_ (make (Dir root)) "/film.mp4" in
      check "it is streamed" (get "streamed" r = Some (Unix.realpath (Filename.concat root "film.mp4")) && get "content-type" r = Some "video/mp4"))

let%test_unit "domains ask at the same time" =
  a_folder (List.init 20 (fun i -> (Printf.sprintf "%d.txt" i, String.make 2000 (Char.chr (65 + i))))) (fun root ->
      let static = make ~cache:15_000 (Dir root) in
      let one () =
        List.for_all (fun k ->
            let i = k mod 20 in
            Gzip.gunzip (ask_ ~headers:[ ("Accept-Encoding", "gzip") ] static (Printf.sprintf "/%d.txt" i)).body = String.make 2000 (Char.chr (65 + i)))
          (List.init 200 Fun.id)
      in
      check "each gets its file" (List.for_all Domain.join (List.init 3 (fun _ -> Domain.spawn one))))
