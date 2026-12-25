(* An answer that is not in memory: a file, or what is made while it is sent. How it goes out depends on the protocol. *)

type out = {
  head : status:int -> headers:Headers.t -> in_pieces:bool -> unit;
  bytes : Cstruct.t -> unit;
  piece : string -> unit;
  last : unit -> unit;
}

type ended = Whole | Cut of string option | Nothing of (exn * Printexc.raw_backtrace) option | Refused of string

let at_once = 64 * 1024

(* A name that a visitor has written can be in it: it must not lead out of its folder, and to the system a path ends at a NUL. *)
let leads_out path = String.contains path '\000' || List.mem ".." (String.split_on_char '/' path)

(* What is there but cannot be opened is a failure, of the rights or for want of files. All else is no file. *)
let opened ~sw ~fs path =
  match Eio.Path.open_in ~sw Eio.Path.(fs / path) with
  | exception (Eio.Io _ as e) -> let backtrace = Printexc.get_raw_backtrace () in Error (if Sys.file_exists path then Some (e, backtrace) else None)
  | file -> (
    match Eio.File.stat file with
    | { kind = `Regular_file; _ } as stat -> Ok (file, stat)
    | _ -> Error None)

(* So much of it as was there when the client was told its size: a log may grow meanwhile, and that must not run into the next answer. *)
let send file out ~first ~length ~sent =
  let buffer = Cstruct.create (min length at_once) in
  let rec go left =
    if left = 0 then Whole
    else
      match Eio.File.pread file ~file_offset:(Optint.Int63.of_int (first + length - left)) [ Cstruct.sub buffer 0 (min left (Cstruct.length buffer)) ] with
      | exception End_of_file -> Cut (Some "the file became shorter while it was sent")
      | exception (Eio.Io _ as e) -> Cut (Some (Access.failure e (Printexc.get_raw_backtrace ())))
      | n ->
        out.bytes (Cstruct.sub buffer 0 n);
        sent := !sent + n;
        go (left - n)
  in
  go length

(* It is the same file as long as it has the same size and was written at the same moment, which the disk knows to the nanosecond. *)
let etag_of (stat : Eio.File.Stat.t) = Printf.sprintf "\"%Lx-%x\"" (Int64.bits_of_float stat.mtime) (Optint.Int63.to_int stat.size)

let send_file out ~(req : Http.request) ~(resp : Http.response) ~(head : int -> Headers.t -> unit) ~sent file (stat : Eio.File.Stat.t) =
  let length = Optint.Int63.to_int stat.size in
  let has_body = req.meth <> Http.HEAD in
  let whole headers = head resp.status (("content-length", string_of_int length) :: headers); if has_body then send file out ~first:0 ~length ~sent else Whole in
  if resp.status <> 200 || (req.meth <> Http.GET && has_body) then (resp.status, whole [])
  else begin
    let etag = match Headers.get resp.headers "etag" with Some etag -> etag | None -> etag_of stat in
    let own = [ ("etag", etag); ("last-modified", Http_date.format stat.mtime); ("accept-ranges", "bytes") ] in
    match Http_semantics.portion ~etag:(Some etag) ~mtime:(Some stat.mtime) ~length req.headers with
    | `Whole -> (200, whole own)
    | `Not_modified -> head 304 own; (304, Whole)
    | `Unsatisfiable -> head 416 (("content-range", Printf.sprintf "bytes */%d" length) :: ("content-length", "0") :: own); (416, Whole)
    | `Part { first; last } ->
      let part = last - first + 1 in
      head 206 (("content-range", Printf.sprintf "bytes %d-%d/%d" first last length) :: ("content-length", string_of_int part) :: own);
      (206, if has_body then send file out ~first ~length:part ~sent else Whole)
  end

let send_pieces out ~(req : Http.request) ~(resp : Http.response) ~head ~sent ~content_type produce =
  let has_body = req.meth <> Http.HEAD in
  (* events are small, and there may be thousands who wait for them *)
  let is_events = String.starts_with ~prefix:"text/event-stream" content_type in
  let gzip =
    if (not is_events) && Responder.encoding ~req ~status:resp.status ~content_type resp.headers = Gzip then Some (if has_body then Some (Gzip.stream ()) else None)
    else None
  in
  let own = if gzip <> None then [ ("content-encoding", "gzip") ] else [] in
  let own = if Mime.compressible content_type && (not is_events) && not (Headers.mem resp.headers "vary") then ("vary", "Accept-Encoding") :: own else own in
  head ~in_pieces:true resp.status own;
  let put s = if s <> "" then begin out.piece s; sent := !sent + String.length s end in
  let emit s = if s <> "" then put (match gzip with Some (Some gzip) -> Gzip.piece gzip s | _ -> s) in
  match if has_body then produce emit with
  | () ->
    if has_body then begin
      (match gzip with Some (Some gzip) -> put (Gzip.ending gzip) | _ -> ());
      out.last ()
    end;
    Whole
  | exception Peer.Gone -> raise Peer.Gone
  | exception e ->
    let why = Access.failure e (Printexc.get_raw_backtrace ()) in
    Eio.Fiber.check (); (* the client is gone *)
    (* without its end, so that the client does not take it for all *)
    Cut (Some why)

let send out ~fs ~(req : Http.request) ~(resp : Http.response) ~sent (stream : Conn.stream) =
  let head ?(in_pieces = false) ~content_type status more =
    let its_own = List.fold_left (fun headers (name, _) -> if Headers.mem headers name then Headers.delete headers name else headers) resp.headers (("content-length", "") :: more) in
    let headers = if Http.has_body status then Headers.put its_own "content-type" content_type else its_own in
    out.head ~status ~headers:(more @ headers) ~in_pieces
  in
  match stream with
  | _ when not (Http.has_body resp.status) -> out.head ~status:resp.status ~headers:resp.headers ~in_pieces:false; (resp.status, Whole)
  | File (path, _) when leads_out path ->
    (404, Refused (Printf.sprintf "send_file does not send %S: a path with \"..\" or a NUL in it could lead out of its folder" path))
  | File (path, content_type) -> (
    Eio.Switch.run @@ fun sw ->
    match opened ~sw ~fs path with
    | Error why -> (404, Nothing why)
    | Ok (file, stat) -> send_file out ~req ~resp ~head:(head ~in_pieces:false ~content_type) ~sent file stat)
  | Chunked (content_type, produce) ->
    (resp.status, send_pieces out ~req ~resp ~head:(fun ~in_pieces status own -> head ~in_pieces ~content_type status own) ~sent ~content_type produce)
