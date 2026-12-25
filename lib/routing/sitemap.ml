(* The protocol of sitemaps.org, 0.9. *)

type entry = { loc : string; modified : float option; changefreq : string option; priority : float option }

let page ?modified ?changefreq ?priority loc =
  { loc; modified; changefreq; priority = Option.map (fun p -> Float.max 0.0 (Float.min 1.0 p)) priority }

let max_urls = 50_000

(* the day alone, in UTC, is what every search engine reads *)
let day t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let is_absolute s = String.starts_with ~prefix:"http://" s || String.starts_with ~prefix:"https://" s

let render ?endpoint entries =
  let b = Buffer.create 4096 in
  Buffer.add_string b {|<?xml version="1.0" encoding="UTF-8"?>|};
  Buffer.add_string b "\n";
  Buffer.add_string b {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">|};
  Buffer.add_string b "\n";
  List.iteri
    (fun i e ->
      if i < max_urls then begin
        let loc = if is_absolute e.loc then Paw_path.address e.loc else Url.absolute ?endpoint e.loc in
        Buffer.add_string b "<url><loc>";
        Buffer.add_string b (Http.escape_html loc);
        Buffer.add_string b "</loc>";
        Option.iter (fun t -> Buffer.add_string b ("<lastmod>" ^ day t ^ "</lastmod>")) e.modified;
        Option.iter (fun f -> Buffer.add_string b ("<changefreq>" ^ Http.escape_html f ^ "</changefreq>")) e.changefreq;
        Option.iter (fun p -> Buffer.add_string b (Printf.sprintf "<priority>%.1f</priority>" p)) e.priority;
        Buffer.add_string b "</url>\n"
      end)
    entries;
  Buffer.add_string b "</urlset>\n";
  Buffer.contents b

let serve ?endpoint entries c =
  Conn.respond c (Http.respond ~content_type:"application/xml; charset=utf-8" (render ?endpoint (entries ())))
