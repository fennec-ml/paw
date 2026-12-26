(* What every answer that is in memory goes through before it is sent. *)

module H = Http
module Sem = Http_semantics

(* the head of gzip alone would eat up what a smaller one saves, and it has room in one packet anyway *)
let worthwhile = 1024

(* One that is the same for the same bytes, and hardly ever for others. It is no protection against somebody who looks for two that have
   the same: that would only make their own page look unchanged to themselves. *)
external hash : string -> int = "paw_hash" [@@noalloc]
let body_etag body = String.concat "" [ "W/\""; Digits.hex (hash body); "\"" ]
let%test "an ETag is the same for the same bytes, and another for others" =
  let texts = [ ""; "a"; "hello"; "world"; "hello world, 16b"; "hello world, 16c"; "iello world, 16b"; String.make 8 '\000'; String.make 16 '\000'; String.make 9 '\128' ] in
  let etags = List.map body_etag texts in
  List.length (List.sort_uniq compare etags) = List.length texts && List.map body_etag texts = etags
  && List.for_all (fun etag -> String.starts_with ~prefix:"W/\"" etag && String.ends_with ~suffix:"\"" etag) etags

let%prop "one bit makes another ETag" = fun (s : string) (at : int) ->
  s = "" || begin
    let at = abs at mod (8 * String.length s) in
    body_etag s <> body_etag (String.mapi (fun i c -> if i = at / 8 then Char.chr (Char.code c lxor (1 lsl (at mod 8))) else c) s)
  end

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
      { H.status; headers = Headers.put headers "Content-Length" (Digits.decimal (String.length body)); body = (if req.meth = H.HEAD then "" else body) }
    end
  end

let%fixture has_header = Headers.mem

let%test "only what can be kept gets one" =
  let etag ?(meth = H.GET) resp = Headers.get (finalize ~req:(H.make_request ~meth ~path:"/" ()) resp).headers "etag" in
  etag (H.text "x") <> None && etag ~meth:HEAD (H.text "x") = etag (H.text "x") && etag ~meth:POST (H.text "x") = None && etag (H.text ~status:404 "x") = None
  && etag (H.text ~headers:[ ("Cache-Control", "no-store") ] "x") = None

let%test_unit "a compressed page is not the same to the byte" =
  let resp = H.html ~headers:[ ("ETag", {|"v1"|}) ] (String.make 5000 'x') in
  let ask headers = finalize ~req:(H.make_request ~meth:GET ~path:"/" ~headers ()) resp in
  let r = ask [ ("accept-encoding", "gzip") ] in
  Hunt_unit.check "it says so" (Headers.get r.headers "etag" = Some {|W/"v1"|} && Headers.get r.headers "content-encoding" = Some "gzip" && Gzip.gunzip r.body = resp.body);
  Hunt_unit.check "and it is good for either" ((ask [ ("if-none-match", {|W/"v1"|}) ]).status = 304 && (ask [ ("if-none-match", {|"v1"|}) ]).status = 304)

let%test "what may not be changed is not" =
  let encoding headers =
    Headers.get (finalize ~req:(H.make_request ~meth:GET ~path:"/" ~headers:[ ("accept-encoding", "gzip") ] ()) (H.html ~headers (String.make 5000 'x'))).headers "content-encoding" in
  encoding [ ("Cache-Control", "no-transform") ] = None && encoding [ ("Content-Encoding", "br") ] = Some "br" && encoding [] = Some "gzip"

let%test "a page that has a date" =
  let date = Http_date.format 1_000_000. in
  let status since = (finalize ~req:(H.make_request ~meth:GET ~path:"/" ~headers:[ ("if-modified-since", Http_date.format since) ] ()) (H.html ~headers:[ ("last-modified", date) ] "x")).status in
  status 1_000_000. = 304 && status 999_999. = 200

let%test_unit "finalize: adds ETag and Content-Length" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = [("content-type", "text/plain")]; body = "hi" } in
  let r = finalize ~now:0.0 ~req resp in
  Hunt_unit.check "has ETag" (has_header r.H.headers "etag");
  Hunt_unit.check "has Content-Length" (has_header r.H.headers "content-length");
  Hunt_unit.check_eq "Content-Length" ~expected:"2" ~got:(Option.get (Headers.get r.H.headers "content-length"))

let%test_unit "finalize: HEAD returns empty body with headers" =
  let req = H.make_request ~meth:H.HEAD ~path:"/" () in
  let resp = { H.status = 200; headers = [("content-type", "text/plain")]; body = "hi" } in
  let r = finalize ~now:0.0 ~req resp in
  Hunt_unit.check "body is empty" (r.H.body = "");
  Hunt_unit.check "has Content-Length" (has_header r.H.headers "content-length")

let%test "finalize: preserves existing ETag" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = [("ETag", "\"custom\"")]; body = "x" } in
  let r = finalize ~now:0.0 ~req resp in
  Headers.get r.H.headers "etag" = Some "\"custom\""

let%test "finalize: small body not compressed" =
  let req = H.make_request ~meth:H.GET ~path:"/" ~headers:[("accept-encoding", "gzip")] () in
  let resp = { H.status = 200; headers = [("content-type", "text/html")]; body = "tiny" } in
  let r = finalize ~now:0.0 ~req resp in
  Headers.get r.H.headers "content-encoding" = None

let%test "finalize: Date header present" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let resp = { H.status = 200; headers = []; body = "" } in
  let r = finalize ~now:0.0 ~req resp in
  has_header r.H.headers "date"

let%test "an error status with no body says what it is; a body or a success is left alone" =
  let req = H.make_request ~meth:H.GET ~path:"/" () in
  let fin r = finalize ~req r in
  let r = fin (H.text ~status:403 "") in
  r.H.body = "403 Forbidden" && Headers.get r.H.headers "content-type" = Some "text/plain; charset=utf-8"
  && (fin (H.text ~status:403 "nope")).H.body = "nope"
  && (fin (H.text ~status:204 "")).H.body = ""
  && (finalize ~req:(H.make_request ~meth:H.HEAD ~path:"/" ()) (H.text ~status:401 "")).H.body = ""

let%test_unit "an answer without a body has nothing that speaks of one, and keeps all else" =
  let req headers = H.make_request ~meth:H.GET ~path:"/" ~headers () in
  let page = H.html ~headers:[ ("Set-Cookie", "flash=; Max-Age=0"); ("Access-Control-Allow-Origin", "https://a.com") ] "<p>Saved</p>" in
  let etag = Option.get (Headers.get (finalize ~req:(req []) page).headers "etag") in
  let again (resp : H.response) = finalize ~req:(req [ ("If-None-Match", etag) ]) resp in
  let speaks_of_a_body (r : H.response) = r.body <> "" || List.exists (Headers.mem r.headers) [ "content-length"; "content-type"; "content-encoding" ] in
  let r = again page in
  Hunt_unit.check "not modified" (r.status = 304 && not (speaks_of_a_body r) && Headers.get r.headers "etag" = Some etag && Headers.mem r.headers "date");
  Hunt_unit.check "its cookie goes along" (Headers.get r.headers "set-cookie" = Some "flash=; Max-Age=0" && Headers.mem r.headers "access-control-allow-origin");
  Hunt_unit.check "what is not there stays a 404" ((again { page with status = 404 }).status = 404);
  let r = finalize ~req:(req []) (H.json ~status:204 {|{"ok":true}|}) in
  Hunt_unit.check "a 204 has none, whatever the app says" (r.status = 204 && not (speaks_of_a_body r))

let%test_unit "a cache is told all that an answer depends on" =
  let req = H.make_request ~meth:H.GET ~path:"/" ~headers:[ ("accept-encoding", "gzip") ] () in
  let vary headers = Headers.get_all (finalize ~req (H.json ~headers (String.make 5000 'x'))).headers "vary" in
  Hunt_unit.check "the encoding" (vary [] = [ "Accept-Encoding" ]);
  Hunt_unit.check "and what the paws have said" (vary [ ("Vary", "Origin"); ("vary", "Cookie") ] = [ "Origin, Cookie, Accept-Encoding" ])
