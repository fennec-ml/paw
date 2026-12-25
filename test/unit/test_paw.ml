(* Paw. *)
open Paw

let%test "under: a prefix covers itself and below, on segment boundaries only" =
  let covers above path = at [ above ] (Conn.make (Http.make_request ~meth:Http.GET ~path ())) in
  covers "/admin" "/admin" && covers "/admin" "/admin/x" && covers "/admin/" "/admin/x" && covers "/admin/" "/admin"
  && (not (covers "/admin" "/administrator")) && (not (covers "/admin" "/")) && covers "/" "/anything" && covers "" "/anything"
let%test "except: everything but the named prefixes" =
  let hits = ref 0 in
  let tag : t = fun c -> incr hits; c in
  let ran path =
    let before = !hits in
    ignore (except [ "/login"; "/invite" ] tag (Conn.make (Http.make_request ~meth:Http.GET ~path ())));
    !hits > before
  in
  ran "/" && ran "/dens/7" && ran "/invitee" && (not (ran "/login")) && not (ran "/invite/abc")

let%test "send: the one content type it names, the headers beside it" =
  let c = send ~content_type:"application/rss+xml" ~headers:[ ("cache-control", "max-age=60") ] "<rss/>"
      (Conn.make (Http.make_request ~meth:Http.GET ~path:"/feed.xml" ())) in
  match Conn.resp c with
  | Some r ->
    List.filter (fun (k, _) -> String.lowercase_ascii k = "content-type") r.Http.headers = [ ("content-type", "application/rss+xml") ]
    && List.mem ("cache-control", "max-age=60") r.Http.headers && r.Http.body = "<rss/>" && r.Http.status = 200
  | None -> false
