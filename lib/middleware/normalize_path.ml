(* Whoever writes a path with too many slashes, a "." or a ".." finds it all the same: a request has the one form of its path. This
   sends them on to that form, with a 308 (permanent, method- and body-preserving, so a POST to ["/x/"] comes again as a POST to
   ["/x"]), for caches and search engines, to which two addresses are two pages. How a letter is escaped is no reason: a proxy on the
   way may write that as it likes, and the browser would go in a circle. *)

let slashes = String.fold_left (fun n c -> if c = '/' then n + 1 else n) 0

let make ?(status = 308) () : Pipeline.t =
 fun c ->
  let path = Conn.path c and raw = Conn.raw_path c in
  (* nearly always the same string *)
  if raw == path || slashes raw <= slashes path then c
  else match Conn.query_string c with "" -> Conn.redirect ~status c path | query -> Conn.redirect ~status c (path ^ "?" ^ query)

let%fixture conn ?(query_string = "") path = Conn.make (Http.make_request ~meth:Http.GET ~path ~query_string ())
let%fixture declined c = Conn.resp c = None
let%fixture loc c = let r = Option.value (Conn.resp c) ~default:(Http.text "") in (r.Http.status, Headers.get r.Http.headers "location")
let%test "trailing slash redirects 308 to canonical" = loc (make () (conn "/foo/")) = (308, Some "/foo")
let%test "multiple trailing slashes collapse" = loc (make () (conn "/a/b///")) = (308, Some "/a/b")
let%test "preserves the query string" = loc (make () (conn ~query_string:"x=1" "/foo/")) = (308, Some "/foo?x=1")
let%test "root is left alone" = declined (make () (conn "/"))
let%test "no trailing slash declines" = declined (make () (conn "/foo"))

let%test "empty names and steps, which lead nowhere else" =
  loc (make () (conn "/a//b")) = (308, Some "/a/b") && loc (make () (conn "/x/.././a")) = (308, Some "/a") && loc (make () (conn "//evil.example/")) = (308, Some "/evil.example")

let%test "how a letter is escaped is no reason" = declined (make () (conn "/it%27s/%61")) && declined (make () (conn "/gr%c3%bcn"))
let%test "custom status" = fst (loc (make ~status:301 () (conn "/foo/"))) = 301
