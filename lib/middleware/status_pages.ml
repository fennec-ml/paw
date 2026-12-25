(* Fill in a body for error responses that have none — so a handler can [Conn.set_status 403 c] (or
   422, 429, …) without also writing a body and still send something sensible. By default it writes
   ["<code> <reason>"] as text; pass [render] for branded HTML/JSON error pages. Registers a
   before_send hook built ONCE in [make]; it only touches responses with status >= 400 AND no body,
   so successful responses are untouched. (Routing 404s / handler exceptions are rendered by the
   server's [~on_error] funnel; this covers statuses a handler sets itself.) *)

module H = Http

let make ?(content_type = "text/plain; charset=utf-8") ?(render : (int -> string option) option) () : Pipeline.t =
  let default_body status = Printf.sprintf "%d %s" status (H.reason_phrase status) in
  let body_for status = match render with Some f -> ( match f status with Some b -> b | None -> default_body status) | None -> default_body status in
  let hook (r : H.response) =
    if r.H.status >= 400 && r.H.body = "" then
      (* the body is ours, so is its type — a status-only answer may still carry the default one *)
      { r with H.body = body_for r.H.status; headers = Headers.put r.H.headers "content-type" content_type }
    else r
  in
  fun c -> Conn.before_send c hook
