(* What every answer that is in memory goes through before it is sent. *)

module H = Http
module Sem = Http_semantics

(* the head of gzip alone would eat up what a smaller one saves, and it has room in one packet anyway *)
let worthwhile = 1024

(* One that is the same for the same bytes, and hardly ever for others. It is no protection against somebody who looks for two that have
   the same: that would only make their own page look unchanged to themselves. Eight bytes at a time. *)
let body_etag body =
  let prime = 0x100000001b3 and n = String.length body in
  let mix h word = (h lxor word) * prime in
  let rec words h i =
    if i + 8 > n then rest h i
    else
      let word = String.get_int64_ne body i in
      let h = mix h (Int64.to_int word) in
      words (h lxor (h lsr 32) lxor Int64.to_int (Int64.shift_right_logical word 63)) (i + 8)
  and rest h i = if i = n then h else rest (mix h (Char.code (String.unsafe_get body i))) (i + 1) in
  let h = mix (words 0x1000000000000077 0) n in
  Printf.sprintf "W/\"%x\"" ((h lxor (h lsr 31)) land max_int)

(* a paw may have said already what an answer depends on, as CORS does with the origin *)
let varies_by_encoding headers =
  match Headers.get_all headers "vary" with
  | [] -> ("Vary", "Accept-Encoding") :: headers
  | several when List.exists (fun v -> v = "*" || Headers.has_token [ ("vary", v) ] "vary" "accept-encoding") several -> headers
  | several -> Headers.put headers "Vary" (String.concat ", " (several @ [ "Accept-Encoding" ]))

(* What says something of the body goes with it. All else stays: a cookie, what CORS says, the id of the request. *)
let without_body ~status headers =
  let of_the_body (k, _) = List.exists (Headers.ci_equal k) [ "content-type"; "content-length"; "content-encoding"; "content-range" ] in
  { H.status; headers = List.filter (fun header -> not (of_the_body header)) headers; body = "" }

(* A paw that refuses says only the status, so that the app can make a page of it. If nobody has, it is said in words. *)
let in_words (resp : H.response) =
  if resp.status >= 400 && resp.body = "" then
    { resp with
      body = Printf.sprintf "%d %s" resp.status (H.reason_phrase resp.status);
      headers = Headers.put resp.headers "Content-Type" "text/plain; charset=utf-8" }
  else resp

let encoding ~(req : H.request) ~status ~content_type headers =
  if status = 206 || (not (Mime.compressible content_type)) || Headers.mem headers "content-encoding" || Headers.has_token headers "cache-control" "no-transform" then
    Sem.Identity
  else Sem.negotiate_encoding ~accept:(Headers.get req.headers "accept-encoding") ()

let finalize ?(now = 0.) ~(req : H.request) resp =
  let { H.status; headers; body } = in_words resp in
  let headers = Headers.put headers "Date" (Http_date.format_cached now) in
  if not (H.has_body status) then without_body ~status headers
  else begin
    let content_type = Option.value (Headers.get headers "content-type") ~default:"application/octet-stream" in
    let encoding = if String.length body < worthwhile then Sem.Identity else encoding ~req ~status ~content_type headers in
    (* a cache has to know of each size that it varies *)
    let headers = if Mime.compressible content_type then varies_by_encoding headers else headers in
    let can_be_kept = (req.meth = H.GET || req.meth = H.HEAD) && status / 100 = 2 in
    let etag =
      match Headers.get headers "etag" with
      | Some etag when encoding = Identity -> Some etag
      | Some etag -> Some (Sem.weak etag)
      | None -> if can_be_kept && not (Headers.has_token headers "cache-control" "no-store") then Some (body_etag body) else None
    in
    let headers = match etag with Some etag -> Headers.put headers "ETag" etag | None -> headers in
    let mtime = if Headers.mem req.headers "if-modified-since" then Option.bind (Headers.get headers "last-modified") Http_date.parse else None in
    (* only for what would be sent otherwise: a page that is not there stays a 404 *)
    if can_be_kept && Sem.not_modified ~etag ~mtime req.headers then without_body ~status:304 headers
    else begin
      let body, headers =
        match encoding with
        | Gzip -> (Gzip.gzip body, ("Content-Encoding", "gzip") :: headers)
        | Deflate -> (Gzip.deflate body, ("Content-Encoding", "deflate") :: headers)
        | Identity | Brotli -> (body, headers)
      in
      { H.status; headers = Headers.put headers "Content-Length" (string_of_int (String.length body)); body = (if req.meth = H.HEAD then "" else body) }
    end
  end
