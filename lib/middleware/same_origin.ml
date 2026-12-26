(* Requests that change something come from our own pages, or from no page. The browser says which it is. *)

let is_safe : Http.meth -> bool = function GET | HEAD | OPTIONS -> true | _ -> false

let make ?(origins = []) () : Pipeline.t =
  let origins = List.map Origin.rule origins in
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

let%test_unit "a page of somebody else changes nothing" =
  let passes ?origins ?(meth = Http.POST) headers =
    let c = make ?origins () (Conn.make (Http.make_request ~meth ~path:"/transfer" ~host:"example.com" ~headers ())) in
    match Conn.resp c with None -> true | Some resp -> resp.status <> 403
  in
  let check what expected passed = Hunt_unit.check what (passed = expected) in
  check "our own" true (passes [ ("Sec-Fetch-Site", "same-origin"); ("Origin", "https://example.com") ]);
  check "typed by the visitor" true (passes [ ("Sec-Fetch-Site", "none") ]);
  check "another site" false (passes [ ("Sec-Fetch-Site", "cross-site"); ("Origin", "https://evil.com") ]);
  check "which hides who it is" false (passes [ ("Sec-Fetch-Site", "cross-site"); ("Origin", "null") ]);
  check "or says nothing" false (passes [ ("Sec-Fetch-Site", "cross-site") ]);
  check "another host of ours, which nobody has named" false (passes [ ("Sec-Fetch-Site", "same-site"); ("Origin", "https://app.example.com") ]);
  check "one that is named" true (passes ~origins:[ "app.example.com" ] [ ("Sec-Fetch-Site", "same-site"); ("Origin", "https://app.example.com") ]);
  check "an old browser on our page" true (passes [ ("Origin", "https://example.com:8443") ]);
  check "an old browser on theirs" false (passes [ ("Origin", "https://evil.com") ]);
  check "no browser" true (passes []);
  check "who only looks" true (passes ~meth:GET [ ("Sec-Fetch-Site", "cross-site") ])
