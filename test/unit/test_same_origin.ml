(* Same_origin. *)
open Same_origin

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
