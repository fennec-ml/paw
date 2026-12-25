(* Sitemap. *)
open Sitemap

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let%test "a urlset of absolute, escaped URLs with their dates" =
  let x = render [ page ~modified:0. "/job/a&b"; page ~changefreq:"daily" ~priority:3.0 "https://cdn.example/x" ] in
  contains x {|<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">|}
  && contains x "<loc>http://localhost/job/a&amp;b</loc><lastmod>1970-01-01</lastmod>"
  && contains x "<loc>https://cdn.example/x</loc><changefreq>daily</changefreq><priority>1.0</priority>"

let%test "capped at the protocol's 50 000 URLs [budget 250ms: renders the full 50 000-URL protocol cap]" =
  let x = render (List.init (max_urls + 3) (fun i -> page ("/p" ^ string_of_int i))) in
  let rec count i n = match String.index_from_opt x i '<' with
    | Some j when j + 5 <= String.length x && String.sub x j 5 = "<url>" -> count (j + 1) (n + 1)
    | Some j -> count (j + 1) n | None -> n in
  count 0 0 = max_urls

let%test "serve answers XML, built per request" =
  let n = ref 0 in
  let h = serve (fun () -> incr n; [ page "/" ]) in
  let c = h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())) in
  let r = Option.get (Conn.resp c) in
  ignore (h (Conn.make (Http.make_request ~meth:Http.GET ~path:"/sitemap.xml" ())));
  r.status = 200 && List.filter (fun (k, _) -> k = "content-type") r.headers = [ ("content-type", "application/xml; charset=utf-8") ]
  && contains r.body "<loc>http://localhost/</loc>" && !n = 2
