(* A few values for each visitor, from one request to the next: in a cookie, or in a store whose key is in the cookie. *)

type data = (string * string) list
type store = { load : string -> data option; save : string -> data -> unit; delete : string -> unit }

let sign ~secret payload = Token.sign ~secret payload
let verify ~secret token = Token.verify ~secret token

(* the store in memory *)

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

(* the session of one request *)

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

(* the cookie *)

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

let%fixture check = Hunt_unit.check

let%test_unit "the store in memory forgets who does not come back" =
  let store = memory_store ~ttl:(-1.) () in
  for i = 1 to 5000 do store.save (string_of_int i) [] done;
  check "over" (store.load "5000" = None);
  let words = Obj.reachable_words (Obj.repr store) in
  check (Printf.sprintf "and gone (%d words)" words) (words < 40_000)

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

(* A browser with one cookie jar: [visit paw use] sends a request, and what [use] does with it is answered. It gives what [use] says
   and the line that sets the cookie, if any. *)

let%fixture browser ?(scheme = "http") ?(cookie = "") () =
  let jar = ref cookie in
  let visit ?(headers = []) paw use =
    let headers = if !jar = "" then headers else ("Cookie", !jar) :: headers in
    let c = paw (Conn.make (Http.make_request ~meth:GET ~path:"/" ~headers ~scheme ())) in
    let said = use c in
    let c = if Conn.answered c then c else Conn.text c "ok" in
    let resp = Conn.apply_before_send c (Option.get (Conn.resp c)) in
    let set = Headers.get resp.headers "set-cookie" in
    Option.iter (fun line -> let pair = List.hd (String.split_on_char ';' line) in jar := if String.ends_with ~suffix:"=" pair then "" else pair) set;
    (said, set)
  in
  (jar, visit)

let%fixture look name c = get c name
let%fixture doing f c = f c; None
let%fixture put name value = doing (fun c -> ignore (set c name value))

let%test "the secret can be changed: what was signed with the one before still counts" =
  let before = "the-secret-of-last-year" and now = "the-secret-of-this-year" in
  let derived secret = Token.mac ~secret (Setting.owner () ^ "\000session") in
  let cookie = "_paw_session=" ^ Token.sign ~secret:(derived before) (encode ~until:(Unix.gettimeofday () +. 100.) [ ("user", "ada") ]) in
  let keys = { Secret.now = derived now; before = Some (derived before) } in
  let jar, visit = browser ~cookie () in
  let paw = with_keys (fun () -> keys) () in
  fst (visit paw (look "user")) = Some "ada" && (ignore (visit paw (put "more" "x")); Token.verify ~secret:keys.now (List.nth (String.split_on_char '=' !jar) 1) <> None)

let make ?secret =
  with_keys
    (match secret with
    | Some secret when String.length secret < Secret.at_least ->
      invalid_arg (Printf.sprintf "Session.make: a secret of %d bytes can be guessed. It takes %d, such as `openssl rand -base64 32` says." (String.length secret) Secret.at_least)
    | Some now -> fun () -> { Secret.now; before = None }
    | None -> Secret.deferred "session")

let%fixture secret_ = "a-stable-server-secret"
let%fixture visitor ?cookie () paw use = let _, visit = browser ?cookie () in visit paw use
let%fixture paw_ ?lifetime ?store ?encrypted () = make ~secret:secret_ ?lifetime ?store ?encrypted ()

let%test_unit "what is set is there the next time, and then the cookie stays as it is" =
  List.iter (fun (what, paw) ->
      let _, visit = browser () in
      check (what ^ ": who only looks gets no cookie") (visit paw (look "user") = (None, None));
      let within, set = visit paw (fun c -> look "user" (set c "user" "ada & bob; 100%")) in
      check (what ^ ": at once") (within = Some "ada & bob; 100%");
      check (what ^ ": a cookie that no script reads") (Hunt_unit.contains (Option.get set) "; HttpOnly" && Hunt_unit.contains (Option.get set) "SameSite=Lax");
      check (what ^ ": the next time") (visit paw (look "user") = (Some "ada & bob; 100%", None));
      check (what ^ ": the same again is no change") (snd (visit paw (put "user" "ada & bob; 100%")) = None);
      ignore (visit paw (fun c -> ignore (delete c "user"); None));
      check (what ^ ": gone") (visit paw (look "user") = (None, None)))
    [ ("cookie", paw_ ()); ("encrypted", paw_ ~encrypted:true ()); ("store", paw_ ~store:(memory_store ()) ()) ]

let%test "what a handler wrote before it failed is not kept" =
  let _, visit = browser () in
  snd (visit (paw_ ()) (doing (fun c -> ignore (put "user" "ada" c); ignore (Conn.fail ~error:"boom" c (Http.text ~status:500 ""))))) = None

let%test_unit "whoever changes the cookie has none" =
  List.iter (fun (what, paw) ->
      let jar, visit = browser () in
      ignore (visit paw (put "user" "ada"));
      jar := !jar ^ "x";
      check what (visit paw (look "user") = (None, None)))
    [ ("signed", paw_ ()); ("encrypted", paw_ ~encrypted:true ()) ]

let%test_unit "an encrypted one cannot be read, and one from before that still counts" =
  let jar, visit = browser () in
  ignore (visit (paw_ ()) (put "user" "ada"));
  let paw = paw_ ~encrypted:true () in
  check "a signed one" (fst (visit paw (look "user")) = Some "ada");
  ignore (visit paw (put "more" "x"));
  check "it is sealed now" (not (String.contains !jar '.'));
  check "and is the same" (fst (visit paw (look "user")) = Some "ada")

let%test_unit "a session ends after its time, and is renewed after half of it" =
  let at seconds = Printf.sprintf "_paw_session=%s" (Token.sign ~secret:secret_ (Printf.sprintf "_exp=%.0f&user=ada" (Unix.gettimeofday () +. seconds))) in
  let visit seconds = visitor ~cookie:(at seconds) () (paw_ ~lifetime:100. ()) (fun c -> (look "user" c, get_all c)) in
  check "it is over" (visit (-1.) = ((None, []), None));
  check "it is fresh" (visit 90. = ((Some "ada", [ ("user", "ada") ]), None));
  check "it is old" (match visit 10. with (Some "ada", _), Some _ -> true | _ -> false)

let%fixture counted_store () =
  let store = memory_store () and log = ref [] in
  let say what id = log := (what, id) :: !log in
  ({ load = store.load; save = (fun id data -> say "save" id; store.save id data); delete = (fun id -> say "delete" id; store.delete id) }, log)

let%test_unit "a store has the values, and the cookie a key" =
  let store, log = counted_store () in
  let paw = paw_ ~store () in
  let jar, visit = browser () in
  ignore (visit paw (look "user"));
  check "nothing for who only looks" (!log = []);
  ignore (visit paw (put "user" "ada"));
  let first = !jar and id = match !log with [ ("save", id) ] -> id | _ -> "" in
  check "saved" (store.load id = Some [ ("user", "ada") ]);
  ignore (visit paw (fun c -> ignore (set (renew c) "role" "admin"); None));
  let id' = match !log with ("save", id') :: ("delete", gone) :: _ when gone = id -> id' | _ -> "" in
  check "another key with the same values" (id' <> id && List.sort compare (Option.get (store.load id')) = [ ("role", "admin"); ("user", "ada") ]);
  check "whoever knows the old one has nothing" (fst (visitor ~cookie:first () paw (look "user")) = None);
  let last = !jar in
  let _, set = visit paw (fun c -> ignore (clear c); None) in
  check "the cookie goes" (!jar = "" && Hunt_unit.contains (Option.get set) "Max-Age=0");
  check "and what it was for" (List.hd !log = ("delete", id') && fst (visitor ~cookie:last () paw (look "user")) = None)

let%test_unit "a key from before it had a date still counts, and gets one" =
  let store = memory_store () in
  store.save "abc" [ ("user", "ada") ];
  let _, visit = browser ~cookie:("_paw_session=" ^ Token.sign ~secret:secret_ "abc") () in
  let said, set = visit (paw_ ~store ()) (look "user") in
  check "it does" (said = Some "ada" && set <> None && visit (paw_ ~store ()) (look "user") = (Some "ada", None))

let%test_unit "the cookie is only for HTTPS where the visitor came with that" =
  let set ?scheme headers = let _, visit = browser ?scheme () in Option.get (snd (visit ~headers (paw_ ()) (put "user" "ada"))) in
  check "a proxy says so" (Hunt_unit.contains (set [ ("X-Forwarded-Proto", "https") ]) "; Secure");
  check "plain HTTP" (not (Hunt_unit.contains (set []) "; Secure"));
  check "over our own HTTPS, whatever the client says" (Hunt_unit.contains (set ~scheme:"https" [ ("X-Forwarded-Proto", "http") ]) "; Secure")

let%test_unit "what cannot work is told" =
  let raises f = match f () with _ -> false | exception (Invalid_argument _ | Failure _) -> true in
  check "a secret that can be guessed" (raises (fun () -> make ~secret:"tooshort" ()));
  check "no session here" (raises (fun () -> set (Conn.make (Http.make_request ~meth:GET ~path:"/" ())) "user" "ada"));
  check "more than has room in a cookie" (raises (fun () -> visitor () (paw_ ()) (put "text" (String.make 5000 'x'))));
  check "a store has room for it" (not (raises (fun () -> visitor () (paw_ ~store:(memory_store ()) ()) (put "text" (String.make 5000 'x')))))
