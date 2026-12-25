(* Requests that change something come from our own pages, or from no page. The browser says which it is. *)

let is_safe : Http.meth -> bool = function GET | HEAD | OPTIONS -> true | _ -> false

let make ?(origins = []) () : Pipeline.t =
  let origins = List.map Origin.pattern origins in
  let may_come c =
    let req = Conn.req c in
    let origin = Origin.of_request req in
    match (Headers.get req.headers "sec-fetch-site", origin) with
    | Some ("same-origin" | "none"), _ -> true
    | _, Some origin when Origin.is_among origins origin -> true
    (* another place on the same site, or on another one *)
    | Some _, _ -> false
    (* a browser from before 2023, or no browser *)
    | None, Some origin -> Origin.host origin = Some (Conn.host c)
    | None, None -> true
  in
  fun c ->
    if is_safe (Conn.meth c) || may_come c then c
    else
      Conn.fail c (Http.text ~status:403 "This came from a page of another site")
        ~error:(Printf.sprintf "it came from a page of %s, and Same_origin.make does not name that among its origins" (Option.value (Origin.of_request (Conn.req c)) ~default:"another site"))
