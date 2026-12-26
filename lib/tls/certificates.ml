(* The life of certificates that an authority gives for a while. Each name has one of its own and is looked after by itself, so that one
   that cannot be checked keeps no other from its certificate. *)

type held = { pem : string; config : Tls_termination.t; from : float; until : float }

type site = {
  name : string;
  declared : bool;  (* or somebody has come for it *)
  mutable held : held option;
  mutable busy : bool;  (* it is looked after just now *)
  mutable failed : int;  (* so many times in a row *)
  mutable next : float;  (* then it is looked after again *)
}

type t = {
  store : Cert_store.t;
  order : show:(string -> unit) -> string -> (string, Acme_client.failure) result;
  approves : string -> bool;
  now : unit -> float;
  sleep : float -> unit;
  tell : string -> unit;
  declared : site list;
  sites : (string, site) Hashtbl.t; (* every domain of the server reads this *)
  lock : Mutex.t;
  wishes : site Eio.Stream.t;
  changed : Eio.Condition.t;
}

(* in words *)

let day at = match Ptime.of_float_s at with Some time -> (let y, m, d = Ptime.to_date time in Printf.sprintf "%d-%02d-%02d" y m d) | None -> "an unknown day"
let span seconds = if seconds < 120. then Printf.sprintf "%.0f s" seconds else if seconds < 7200. then Printf.sprintf "%.0f min" (seconds /. 60.) else Printf.sprintf "%.0f h" (seconds /. 3600.)

(* what is kept for a name *)

(* where a name is proven through the DNS: at the same place as all the names right below it *)
let below name = if String.starts_with ~prefix:"*." name then String.sub name 2 (String.length name - 2) else name

let read pem =
  match X509.Certificate.decode_pem_multiple pem with
  | Ok (own :: _) -> (
    let from, until = X509.Certificate.validity own in
    match Tls_termination.of_pem ~cert:pem ~key:pem with
    | config -> Some { pem; config; from = Ptime.to_float_s from; until = Ptime.to_float_s until }
    | exception Failure _ -> None)
  | Ok [] | Error _ -> None

let%fixture days = 86400.

(* what an authority gives now, for so long *)
let%fixture given ~now ?(lasts = 90. *. days) name =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate `P256 and subject = Common_name.subject name in
  let request = Result.get_ok (X509.Signing_request.create subject key) in
  let extensions = X509.Extension.(singleton Subject_alt_name (false, X509.General_name.(singleton DNS [ name ]))) in
  let time at = Option.get (Ptime.of_float_s (Float.of_int (int_of_float at))) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(time now) ~valid_until:(time (now +. lasts)) ~extensions key subject) in
  X509.Private_key.encode_pem key ^ X509.Certificate.encode_pem certificate

let%test "nothing breaks with what is no certificate, or one for another key" =
  let one = given ~now:0. "a.test" and other = given ~now:0. "a.test" in
  let cut text = String.sub text 0 (String.length text / 2) in
  let key_of pem = List.hd (String.split_on_char 'C' pem) in
  List.for_all (fun pem -> read pem = None) [ ""; "nonsense"; cut one; key_of one; X509.Private_key.encode_pem (X509.Private_key.generate `P256) ^ other ] && read one <> None

let hold t site held =
  site.held <- Some held;
  t.tell (Printf.sprintf "%s has a certificate until %s" site.name (day held.until))

(* The newer one is for both, this process and the store: another process may have got it, or the store could not take it when it came. *)
let agree t site =
  let key = site.name ^ ".pem" and until = Option.fold ~none:neg_infinity ~some:(fun (one : held) -> one.until) in
  let kept = Option.bind (t.store.get key) read in
  match (kept, site.held) with
  | Some kept, held when kept.until > until held -> hold t site kept
  | kept, Some held when held.until > until kept -> t.store.put key held.pem
  | _ -> ()

(* a third of its time is left to get the next one, whether that is a month or two days *)
let renewal { from; until; _ } = until -. ((until -. from) /. 3.)
let due t site = match site.held with None -> true | Some held -> renewal held <= t.now ()

let hour = 3600.

(* An authority allows so many failed checks of a name within an hour, for all processes together, and those that have ended count too. *)
let allowed = 5

let failures t name =
  let recent at = at <= t.now () && t.now () -. at < hour in
  String.split_on_char '\n' (Option.value (t.store.get name) ~default:"") |> List.filter_map float_of_string_opt |> List.filter recent

let order t site : (unit, Acme_client.failure) result =
  let noted = below site.name ^ ".failed" in
  match failures t noted with
  | oldest :: _ as failed when List.length failed >= allowed ->
    Error { why = Printf.sprintf "%d checks have failed within an hour, and the authority allows no more" allowed; checked = false; again_in = Some (oldest +. hour -. t.now ()) }
  | failed -> (
    if failed = [] then t.store.delete noted;
    let proof = site.name ^ ".challenge" in
    match Fun.protect ~finally:(fun () -> t.store.delete proof) (fun () -> t.order ~show:(t.store.put proof) site.name) with
    | Ok pem -> (
      match read pem with
      | None -> Error { why = "what the authority gave is no certificate for the key that was made for it"; checked = false; again_in = None }
      | Some held ->
        hold t site held;
        t.store.put (site.name ^ ".pem") pem;
        Ok ())
    | Error failure ->
      if failure.checked then t.store.put noted (String.concat "\n" (List.map (Printf.sprintf "%.0f") (failed @ [ t.now () ])));
      Error failure)

let rec look ?(tries = 300) t site =
  agree t site;
  if not (due t site) then Ok ()
  else begin
    let outcome = ref None in
    ignore (t.store.with_lease (below site.name) (fun () -> agree t site; outcome := Some (if due t site then order t site else Ok ())));
    match !outcome with
    | Some outcome -> outcome
    | None when tries = 0 -> Error { why = "another order for it has been under way for ten minutes"; checked = false; again_in = None }
    | None -> t.sleep 2.; look ~tries:(tries - 1) t site
  end

(* half a minute after the first failure, then twice as long each time, up to an hour *)
let pause failed = Float.min hour (30. *. Float.pow 2. (float (failed - 1)))

let look_after t site =
  site.busy <- true;
  let outcome = match look t site with outcome -> outcome | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception e -> Error (Acme_client.failure e) in
  (match outcome with
  | Ok () ->
    site.failed <- 0;
    (* a clock that is wrong makes each one due at once *)
    site.next <- Float.max (t.now () +. hour) (Option.fold ~none:0. ~some:renewal site.held)
  | Error { why; again_in; _ } ->
    site.failed <- site.failed + 1;
    let pause = Float.max (pause site.failed) (Option.value again_in ~default:0.) in
    site.next <- t.now () +. pause;
    t.tell
      (match site.held with
      | None -> Printf.sprintf "no certificate for %s yet, the next try is in %s: %s" site.name (span pause) why
      | Some { until; _ } when not (due t site) ->
        Printf.sprintf "the certificate for %s until %s could not be kept, so that a server which starts anew has to order another. The next try is in %s: %s" site.name (day until) (span pause) why
      | Some { until; _ } ->
        Printf.sprintf "no new certificate for %s, whose old one %s on %s, the next try is in %s: %s" site.name (if t.now () < until then "ends" else "ended") (day until) (span pause) why));
  site.busy <- false;
  Eio.Condition.broadcast t.changed

(* in steps, for the clock of a machine may be set, or stand still while it sleeps *)
let rec rest t site =
  let left = site.next -. t.now () in
  if left > 0. then (t.sleep (Float.min left hour); rest t site)

(* of the app, which may not be able to say *)
let approved t name ~else_ =
  try t.approves name with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.tell (Printf.sprintf "whether %s may have a certificate is not known, since ~on_demand raised: %s" name (Acme_client.failure e).why); else_

let rec life t site =
  look_after t site;
  if site.declared then (rest t site; life t site)
  else if site.held <> None then begin
    rest t site;
    if approved t site.name ~else_:true then life t site else Mutex.protect t.lock (fun () -> Hashtbl.remove t.sites site.name)
  end
  (* else it has to wait until somebody comes again *)

let keep ~sw t =
  let look_after site = Eio.Fiber.fork_daemon ~sw (fun () -> life t site; `Stop_daemon) in
  let begin_ site =
    if site.held = None then t.tell (Printf.sprintf "%s has no certificate yet, and nobody gets an answer there until one has come. It is being ordered" site.name);
    look_after site
  in
  List.iter begin_ t.declared;
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do look_after (Eio.Stream.take t.wishes) done; `Stop_daemon)

(* for each connection *)

let known t name =
  let any_below = match String.index_opt name '.' with Some dot -> "*" ^ String.sub name dot (String.length name - dot) | None -> name in
  Mutex.protect t.lock (fun () -> match Hashtbl.find_opt t.sites name with Some site -> Some site | None -> Hashtbl.find_opt t.sites any_below)

(* "" and "." are names, too: of the root of all domains *)
let is_host name = match Domain_name.of_string name with Ok name -> Domain_name.count_labels name > 0 && Result.is_ok (Domain_name.host name) | Error _ -> false
let site ~declared name = { name; declared; held = None; busy = declared; failed = 0; next = 0. }

(* nobody looks after it: somebody has come for it before, and there was none to be had *)
let is_idle t (site : site) = not (site.declared || site.busy || site.held <> None || t.now () < site.next)

let wish t name =
  Mutex.protect t.lock @@ fun () ->
  let site = match Hashtbl.find_opt t.sites name with Some site -> site | None -> (let site = site ~declared:false name in Hashtbl.add t.sites name site; site) in
  if is_idle t site then (site.busy <- true; Eio.Stream.add t.wishes site);
  site

let certificate t wanted =
  let config site = Option.map (fun held -> held.config) site.held in
  let after_the_look site = Eio.Condition.loop_no_mutex t.changed (fun () -> if site.busy && site.held = None then None else Some (config site)) in
  let first () = List.find_map config t.declared in
  match Option.map String.lowercase_ascii wanted with
  | None -> first ()
  | Some name -> (
    match known t name with
    | Some site when not (is_idle t site) -> after_the_look site
    | Some _ | None -> if is_host name && approved t name ~else_:false then after_the_look (wish t name) else first ())

(* anybody asks, for any host: a store that an app has made gets to see nothing but names *)
let proof t ~host ~token =
  let host = String.lowercase_ascii host in
  match if is_host host then t.store.get (host ^ ".challenge") else None with
  | Some shown when token <> "" && String.starts_with ~prefix:(token ^ ".") shown -> Some shown
  | _ -> None

let make ~now ~sleep ~tell ~store ~order ?(on_demand = fun _ -> false) names =
  let sites = Hashtbl.create 8 in
  let declared = List.map (fun name -> let site = site ~declared:true name in Hashtbl.replace sites name site; site) names in
  let t = { store; order; approves = on_demand; now; sleep; tell; declared; sites; lock = Mutex.create (); wishes = Eio.Stream.create max_int; changed = Eio.Condition.create () } in
  (* what is wrong with a store is told of when the name is looked after *)
  List.iter (fun site -> try agree t site with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()) declared;
  t
