(* What a browser should not do with our pages. *)

let usual = [ ("X-Content-Type-Options", "nosniff"); ("X-Frame-Options", "SAMEORIGIN"); ("Referrer-Policy", "strict-origin-when-cross-origin") ]

let make ?(extra = []) () : Pipeline.t =
  let usual = List.filter (fun (name, _) -> not (Headers.mem extra name)) usual in
  let add r =
    let kept = if extra = [] then r.Http.headers else List.filter (fun (name, _) -> not (Headers.mem extra name)) r.Http.headers in
    { r with Http.headers = List.fold_left (fun all (name, value) -> if Headers.mem all name then all else (name, value) :: all) (extra @ kept) usual }
  in
  fun c -> Conn.before_send c add
