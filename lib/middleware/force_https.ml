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
