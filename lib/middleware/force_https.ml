(* Nobody stays with plain HTTP. *)

let make ?(status = 308) ?hsts ?(subdomains = true) () : Pipeline.t =
  let promise =
    Option.map (fun seconds -> [ ("Strict-Transport-Security", Printf.sprintf "max-age=%d%s" seconds (if subdomains then "; includeSubDomains" else "")) ]) hsts
  in
  let promised = Option.map Set_header.make promise in
  fun c ->
    if Conn.over_https c then match promised with Some add -> add c | None -> c
    else if Conn.host c = "" then c (* nobody can say where to *)
    else
      let query = match Conn.query_string c with "" -> "" | query -> "?" ^ query in
      Conn.redirect ~status c ("https://" ^ Conn.host c ^ Conn.path c ^ query)

let%fixture req ?(host = "") ?(headers = []) ?scheme path = Http.make_request ~meth:Http.GET ~path ~headers ~host ?scheme ()
let%fixture resp_of c = Option.value (Conn.resp c) ~default:(Http.text ~status:404 "")
let%fixture finalize c = Conn.apply_before_send c (resp_of c)

let%test "http -> 308 (method/body preserving)" =
  let fh = make () in
  let c = fh (Conn.make (req ~host:"example.com" "/a/b")) in
  (resp_of c).Http.status = 308

let%test "redirects to https target" =
  let fh = make () in
  let c = fh (Conn.make (req ~host:"example.com" "/a/b")) in
  Headers.get (resp_of c).Http.headers "location" = Some "https://example.com/a/b"

let%test "already https declines" =
  let fh = make () in
  let c2 = fh (Conn.make (req ~host:"example.com" ~headers:[ ("x-forwarded-proto", "https") ] "/")) in
  not (Conn.answered c2)

let%test "X-Forwarded-Proto list 'https, http' declines (no loop)" =
  let fh = make () in
  let c3 = fh (Conn.make (req ~host:"example.com" ~headers:[ ("x-forwarded-proto", "https, http") ] "/")) in
  not (Conn.answered c3)

let%test "nobody who is here over https is sent in a circle, whatever they say" =
  not (Conn.answered (make () (Conn.make (req ~host:"example.com" ~scheme:"https" ~headers:[ ("x-forwarded-proto", "http") ] "/"))))

let%test_unit "hsts emitted on https response" =
  let fh2 = make ~hsts:31536000 () in
  let cs = fh2 (Conn.make (req ~host:"example.com" ~headers:[ ("x-forwarded-proto", "https") ] "/")) in
  let rs = finalize (Conn.text cs "x") in
  Hunt_unit.check "hsts present" (Headers.get rs.Http.headers "strict-transport-security" <> None)

let%test "the hosts below need not be in the promise" =
  let c = make ~hsts:300 ~subdomains:false () (Conn.make (req ~host:"example.com" ~scheme:"https" "/")) in
  Headers.get (finalize (Conn.text c "x")).Http.headers "strict-transport-security" = Some "max-age=300"
