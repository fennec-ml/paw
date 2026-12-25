(* Files of a folder, or of the program itself. *)

module Sem = Http_semantics

type source = Dir of string | Embedded of string * (string -> string option)

(* The steps of a path are gone by now, but a name in it may still be one behind its escapes ("..%2F..%2Fetc"), or have a NUL, where
   open() would end it. No file here is named so. One that begins with a dot is there for somebody else (.git, .env), but for the
   folder that a standard has (RFC 8615). Whether a file is below the root, and not only seems to be, is for [is_below]. *)
let key path =
  let names_a_file name =
    Paw_path.is_name name
    && (not (String.exists (fun c -> c = '/' || Char.code c < 0x20 || Char.code c = 0x7f) name))
    && (name.[0] <> '.' || name = ".well-known")
  in
  match Paw_path.names path with
  | [] -> Some "index.html"
  | names -> if List.for_all names_a_file names then Some (String.concat "/" names) else None

(* ---- what is kept of a file ---- *)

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

(* ---- where they come from ---- *)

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

(* ---- the answer ---- *)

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
