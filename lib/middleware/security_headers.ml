(* What a browser should not do with our pages. *)

let usual = [ ("X-Content-Type-Options", "nosniff"); ("X-Frame-Options", "SAMEORIGIN"); ("Referrer-Policy", "strict-origin-when-cross-origin") ]

let make ?(extra = []) () : Pipeline.t =
  let usual = List.filter (fun (name, _) -> not (Headers.mem extra name)) usual in
  let add r =
    let kept = if extra = [] then r.Http.headers else List.filter (fun (name, _) -> not (Headers.mem extra name)) r.Http.headers in
    { r with Http.headers = List.fold_left (fun all (name, value) -> if Headers.mem all name then all else (name, value) :: all) (extra @ kept) usual }
  in
  fun c -> Conn.before_send c add

let%fixture req path = Http.make_request ~meth:Http.GET ~path ()
let%fixture finalize c = Conn.apply_before_send c (Option.value (Conn.resp c) ~default:(Http.text ~status:404 ""))

let%test_unit "default nosniff + extra CSP + extra X-Frame-Options" =
  let sh = make ~extra:[ ("Content-Security-Policy", "default-src 'self'"); ("X-Frame-Options", "DENY") ] () in
  let r = finalize (Conn.text (sh (Conn.make (req "/"))) "x") in
  Hunt_unit.check "nosniff present" (Headers.get r.Http.headers "x-content-type-options" = Some "nosniff");
  Hunt_unit.check "extra CSP added" (Headers.get r.Http.headers "content-security-policy" = Some "default-src 'self'");
  Hunt_unit.check "extra overrides X-Frame-Options" (Headers.get r.Http.headers "x-frame-options" = Some "DENY")

let%test "default nosniff present" =
  let sh = make () in
  let r = finalize (Conn.text (sh (Conn.make (req "/"))) "x") in
  Headers.get r.Http.headers "x-content-type-options" = Some "nosniff"

let%test "extra CSP added" =
  let sh = make ~extra:[ ("Content-Security-Policy", "default-src 'self'") ] () in
  let r = finalize (Conn.text (sh (Conn.make (req "/"))) "x") in
  Headers.get r.Http.headers "content-security-policy" = Some "default-src 'self'"
