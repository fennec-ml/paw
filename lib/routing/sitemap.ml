(* The protocol of sitemaps.org, 0.9. *)

type entry = { loc : string; modified : float option; changefreq : string option; priority : float option; languages : (string * string) list }

let page ?modified ?changefreq ?priority ?(languages = []) loc =
  { loc; modified; changefreq; languages; priority = Option.map (fun p -> Float.max 0.0 (Float.min 1.0 p)) priority }

let max_urls = 50_000

(* the day alone, in UTC, is what every search engine reads *)
let day t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let is_absolute s = String.starts_with ~prefix:"http://" s || String.starts_with ~prefix:"https://" s

let render ?endpoint entries =
  let address loc = Http.escape_html (if is_absolute loc then Path.address loc else Url.absolute ?endpoint loc) in
  let b = Buffer.create 4096 in
  Buffer.add_string b {|<?xml version="1.0" encoding="UTF-8"?>|};
  Buffer.add_string b "\n";
  Buffer.add_string b {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"|};
  if List.exists (fun e -> e.languages <> []) entries then Buffer.add_string b {| xmlns:xhtml="http://www.w3.org/1999/xhtml"|};
  Buffer.add_string b ">";
  Buffer.add_string b "\n";
  List.iteri
    (fun i e ->
      if i < max_urls then begin
        Buffer.add_string b "<url><loc>";
        Buffer.add_string b (address e.loc);
        Buffer.add_string b "</loc>";
        Option.iter (fun t -> Buffer.add_string b ("<lastmod>" ^ day t ^ "</lastmod>")) e.modified;
        Option.iter (fun f -> Buffer.add_string b ("<changefreq>" ^ Http.escape_html f ^ "</changefreq>")) e.changefreq;
        Option.iter (fun p -> Buffer.add_string b (Printf.sprintf "<priority>%.1f</priority>" p)) e.priority;
        List.iter (fun (language, loc) -> Printf.bprintf b {|<xhtml:link rel="alternate" hreflang="%s" href="%s"/>|} (Http.escape_html language) (address loc)) e.languages;
        Buffer.add_string b "</url>\n"
      end)
    entries;
  Buffer.add_string b "</urlset>\n";
  Buffer.contents b

let%fixture contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let%test "a urlset of absolute, escaped URLs with their dates" =
  let x = render [ page ~modified:0. "/job/a&b"; page ~changefreq:"daily" ~priority:3.0 "https://cdn.example/x" ] in
  contains x {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">|}
  && contains x "<loc>http://localhost/job/a&amp;b</loc><lastmod>1970-01-01</lastmod>"
  && contains x "<loc>https://cdn.example/x</loc><changefreq>daily</changefreq><priority>1.0</priority>"

let%test "the same page in other languages stands beside it" =
  let languages = [ ("en", "/en/fox"); ("de", "/de/fuchs"); ("x-default", "/en/fox") ] in
  let x = render [ page ~languages "/en/fox" ] in
  contains x {|0.9" xmlns:xhtml="http://www.w3.org/1999/xhtml">|}
  && contains x {|<loc>http://localhost/en/fox</loc><xhtml:link rel="alternate" hreflang="en" href="http://localhost/en/fox"/><xhtml:link rel="alternate" hreflang="de" href="http://localhost/de/fuchs"/>|}

let%test "capped at the protocol's 50 000 URLs [budget 250ms: renders the full 50 000-URL protocol cap]" =
  let x = render (List.init (max_urls + 3) (fun i -> page ("/p" ^ string_of_int i))) in
  let rec count i n = match String.index_from_opt x i '<' with
    | Some j when j + 5 <= String.length x && String.sub x j 5 = "<url>" -> count (j + 1) (n + 1)
    | Some j -> count (j + 1) n | None -> n in
  count 0 0 = max_urls

let serve ?endpoint entries c =
  Conn.respond c (Http.respond ~content_type:"application/xml; charset=utf-8" (render ?endpoint (entries ())))

let%test "serve answers XML, built per request" =
  let n = ref 0 in
  let h = serve (fun () -> incr n; [ page "/" ]) in
  let c = h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())) in
  let r = Option.get (Conn.resp c) in
  ignore (h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())));
  r.status = 200 && List.filter (fun (k, _) -> k = "content-type") r.headers = [ ("content-type", "application/xml; charset=utf-8") ]
  && contains r.body "<loc>http://localhost/</loc>" && !n = 2
