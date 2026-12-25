(* A few values for each visitor, from one request to the next: in a cookie, or in a store whose key is in the cookie. *)

type data = (string * string) list
type store = { load : string -> data option; save : string -> data -> unit; delete : string -> unit }

let sign ~secret payload = Token.sign ~secret payload
let verify ~secret token = Token.verify ~secret token

(* ---- the store in memory ---- *)

let memory_store ?(ttl = 86400.) () =
  let sessions = Hashtbl.create 256 and mutex = Mutex.create () and next_sweep = ref 1024 in
  let locked f = Mutex.protect mutex f in
  (* nobody comes back for most of them, so once there are twice as many as were left the last time, the old ones go *)
  let sweep now =
    if Hashtbl.length sessions >= !next_sweep then begin
      Hashtbl.filter_map_inplace (fun _ (until, data) -> if now < until then Some (until, data) else None) sessions;
      next_sweep := max 1024 (2 * Hashtbl.length sessions)
    end
  in
  { load = (fun id -> locked (fun () -> match Hashtbl.find_opt sessions id with Some (until, data) when Unix.gettimeofday () < until -> Some data | _ -> None));
    save = (fun id data -> locked (fun () -> let now = Unix.gettimeofday () in sweep now; Hashtbl.replace sessions id (now +. ttl, data)));
    delete = (fun id -> locked (fun () -> Hashtbl.remove sessions id)) }

(* ---- the session of one request ---- *)

type t = {
  before : data;
  mutable data : data;
  until : float option;  (* none: there was none, or it is from before the cookie said so *)
  id : string option;  (* its key in the store *)
  mutable is_renewed : bool;
}

let key : t Assigns.key = Assigns.key "paw.session"
let current c = Conn.get c key
let active c = Option.is_some (current c)
let get c name = Option.bind (current c) (fun session -> List.assoc_opt name session.data)
let is_ours (name, _) = String.starts_with ~prefix:"_" name
let get_all c = match current c with Some session -> List.filter (fun entry -> not (is_ours entry)) session.data | None -> []

let changing f c =
  match current c with
  | Some session -> f session; c
  | None -> failwith "Session: this route has none. Put Session.make () before what uses it."

let set c name value = changing (fun session -> session.data <- (name, value) :: List.remove_assoc name session.data) c
let delete c name = changing (fun session -> session.data <- List.remove_assoc name session.data) c
let clear c = changing (fun session -> session.data <- []; session.is_renewed <- true) c
let renew c = changing (fun session -> session.is_renewed <- true) c

(* ---- the cookie ---- *)

(* The data, or the key in the store, and until when. *)
let encode ~until pairs = Http.encode_query (("_exp", Printf.sprintf "%.0f" until) :: pairs)

let decode payload =
  let pairs = Http.parse_query payload in
  (List.filter (fun (name, _) -> name <> "_exp") pairs, Option.bind (List.assoc_opt "_exp" pairs) float_of_string_opt)

let nobody = { before = []; data = []; until = None; id = None; is_renewed = false }

let load ~store ~now payload =
  let pairs, until = decode payload in
  if Option.fold until ~none:false ~some:(fun until -> now > until) then { nobody with until }
  else
    match store with
    | None -> { nobody with before = pairs; data = pairs; until }
    | Some store -> (
      let id = match pairs with [ ("_id", id) ] -> id | _ -> payload (* from before there was an [_exp] beside it *) in
      match store.load id with Some data -> { nobody with before = data; data; until; id = Some id } | None -> nobody)

(* what a browser takes: a larger one it drops without a word, and the visitor is signed out *)
let largest = 4096

let with_keys secrets ?cookie ?(path = "/") ?domain ?(lifetime = 86400.) ?(same_site = Cookie.Lax) ?(http_only = true) ?secure ?(encrypted = false) ?store () : Pipeline.t =
  let cookie = match cookie with Some name -> name | None -> "_" ^ Setting.owner () ^ "_session" in
  let opened token =
    let { Secret.now; before } = secrets () in
    let by secret =
      if String.contains token '.' then Token.verify ~secret token else Token.unseal ~secret token
    in
    match by now with Some _ as payload -> payload | None -> Option.bind before by
  in
  let closed payload = let secret = (secrets ()).now in if encrypted then Token.seal ~secret payload else Token.sign ~secret payload in
  let set_cookie c ~value ~max_age (resp : Http.response) =
    let secure = match secure with Some said -> said | None -> Conn.over_https c in
    { resp with headers = ("set-cookie", Cookie.to_set_cookie ~name:cookie ~value ~path ?domain ~max_age ~secure ~http_only ~same_site ()) :: resp.headers }
  in
  let forget session = match (store, session.id) with Some store, Some id -> store.delete id | _ -> () in
  let save c session resp =
    let now = Unix.gettimeofday () in
    let has_changed = session.data != session.before && List.sort compare session.data <> List.sort compare session.before in
    let is_old = match session.until with Some until -> now > until -. (lifetime /. 2.) | None -> session.id <> None in
    if Conn.error c <> None (* what a handler did that has failed is not kept *) then resp
    else if session.data = [] then
      if session.before = [] then resp
      else begin
        forget session;
        set_cookie c ~value:"" ~max_age:0 resp
      end
    else if not (has_changed || is_old || session.is_renewed) then resp
    else begin
      let pairs =
        match store with
        | None -> session.data
        | Some store ->
          if session.is_renewed then forget session;
          let id = match session.id with Some id when not session.is_renewed -> id | _ -> Token.fresh () in
          store.save id session.data;
          [ ("_id", id) ]
      in
      let value = closed (encode ~until:(now +. lifetime) pairs) in
      if String.length cookie + String.length value > largest then
        failwith (Printf.sprintf "Session: %d bytes are too much for a cookie, of which a browser takes %d. Keep less in it, or give Session.make a ~store." (String.length value) largest);
      set_cookie c ~value ~max_age:(int_of_float lifetime) resp
    end
  in
  fun c ->
    let session = match Option.bind (Conn.cookie c cookie) opened with Some payload -> load ~store ~now:(Unix.gettimeofday ()) payload | None -> nobody in
    let session = { session with data = session.data } (* of its own, for it is written to *) in
    Conn.before_send (Conn.assign c key session) (save c session)

let make ?secret =
  with_keys
    (match secret with
    | Some secret when String.length secret < Secret.at_least ->
      invalid_arg (Printf.sprintf "Session.make: a secret of %d bytes can be guessed. It takes %d, such as `openssl rand -base64 32` says." (String.length secret) Secret.at_least)
    | Some now -> fun () -> { Secret.now; before = None }
    | None -> Secret.deferred "session")
