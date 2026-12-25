(* How a server comes to its certificate, decided once for all that serve: one of its own, one that an authority gives, or for
   development one that it makes for itself. *)

type t = {
  certificate : string option -> Tls.Config.server option;
  proof : host:string -> token:string -> string option;
  keep : sw:Eio.Switch.t -> unit;
  ordered : bool; (* an authority looks at the port of plain HTTP *)
}

let from certificate = { certificate; proof = (fun ~host:_ ~token:_ -> None); keep = (fun ~sw:_ -> ()); ordered = false }
let certificate t = t.certificate
let keep ~sw t = t.keep ~sw

let tell line = Setting.tell "%s" line

(* ──── which certificate ──── *)

(* The names of the endpoints that a certificate can be ordered for, in their order, and those that lack something for it. What only
   this machine calls itself is none of them. *)
let names ~wildcards endpoints =
  let own host = host = "localhost" || String.ends_with ~suffix:".localhost" host in
  let add (names, without) host =
    match Host_pattern.of_string host with
    | Ok (Exact name) when not (own name || List.mem name names) -> (name :: names, without)
    | Ok (Suffix below) when own below -> (names, without)
    | Ok (Suffix below) -> if wildcards then (("*" ^ below) :: names, without) else (names, ("*" ^ below) :: without)
    | Ok (Exact _ | Any) | Error _ -> (names, without)
  in
  let names, without = List.fold_left add ([], []) (List.concat_map Endpoint.hosts endpoints) in
  (List.rev names, List.rev without)

let ordered acme ~net ~clock endpoints =
  let names, without = match Acme.domains acme with Some names -> (List.map Host_pattern.normalize names, []) | None -> names ~wildcards:(Acme.wildcards acme) endpoints in
  if names = [] && not (Acme.any_name acme) then
    Error (Printf.sprintf "~acme orders certificates for the hosts of the endpoints, and none of them names one, such as Paw.endpoint ~hosts:[ \"example.com\" ]. %s=0 does without, for a server behind a proxy that has the certificate" (Setting.name "ACME"))
  else begin
    if not (Acme.any_name acme) then List.iter (fun name -> tell (name ^ " gets no certificate: one for a wildcard needs a ~dns_provider (Acme.auto)")) without;
    let live certificates =
      { certificate = Certificates.certificate certificates; proof = Certificates.proof certificates; keep = (fun ~sw -> Certificates.keep ~sw certificates); ordered = true }
    in
    Result.map live (Acme.certificates acme ~net ~clock ~tell names)
  end

let choose ~dev ~net ~clock ?tls ?acme endpoints =
  let ( let* ) = Result.bind in
  let* order = Setting.switch "ACME" in
  let* own = Setting.switch "DEV_TLS" in
  match (acme, tls) with
  | Some acme, _ when Option.value order ~default:(not dev) -> Result.map Option.some (ordered acme ~net ~clock endpoints)
  | _, Some tls -> Ok (Some (from (fun _ -> Some tls)))
  | _, None when dev && own = Some true ->
    let hosts = List.concat_map Endpoint.hosts endpoints |> List.filter_map (fun host -> match Host_pattern.of_string host with Ok (Exact name) -> Some name | _ -> None) in
    let tls = Tls_termination.self_signed ~hosts:(List.sort_uniq compare ("localhost" :: hosts)) () in
    Ok (Some (from (fun _ -> Some tls)))
  | _, None -> Ok None

(* ──── the port of plain HTTP ──── *)

(* In development nobody comes there, unless an authority is to look. A host may want https at the usual port of plain HTTP, and then
   there is none for that. *)
let plain_port t ~dev ~https = Result.map (fun port -> if (t.ordered || not dev) && port <> https then Some port else None) (Listener.plain_port ())

let looked_for = "/.well-known/acme-challenge/"

(* Behind something that leads the usual ports to others, a visitor knows only the usual ones. Who names ours came to it directly, and
   finds the other one there too. *)
let onward ~plain ~https c =
  let asked = Option.value (Conn.req_header c "host") ~default:"" in
  let port = if String.ends_with ~suffix:(Printf.sprintf ":%d" plain) asked then Printf.sprintf ":%d" https else "" in
  let query = (Conn.req c).Http.query_string in
  "https://" ^ Conn.host c ^ port ^ Conn.path c ^ if query = "" then "" else "?" ^ query

let answer_plain t ~plain ~https : Pipeline.t =
 fun c ->
  let path = Conn.path c in
  if String.starts_with ~prefix:looked_for path then
    let start = String.length looked_for in
    match t.proof ~host:(Conn.host c) ~token:(String.sub path start (String.length path - start)) with
    | Some proof -> Conn.text c proof
    | None -> Conn.text c ~status:404 "no certificate is being ordered with this"
  else if Conn.host c = "" then Conn.text c ~status:400 "which host?"
  else Conn.redirect ~status:308 c (onward ~plain ~https c)
