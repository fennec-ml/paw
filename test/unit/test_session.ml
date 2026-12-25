(* Session. *)
open Session

let secret_ = "a-stable-server-secret"
let check = Hunt_unit.check

(* A browser with one cookie jar: [visit paw use] sends a request, and what [use] does with it is answered. It gives what [use] says
   and the line that sets the cookie, if any. *)
let browser_ ?(scheme = "http") ?(cookie = "") () =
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

let visitor_ ?cookie () paw use = let _, visit = browser_ ?cookie () in visit paw use

let look name c = get c name
let doing f c = f c; None
let put name value = doing (fun c -> ignore (set c name value))
let paw_ ?lifetime ?store ?encrypted () = make ~secret:secret_ ?lifetime ?store ?encrypted ()

let%test_unit "what is set is there the next time, and then the cookie stays as it is" =
  List.iter (fun (what, paw) ->
      let _, visit = browser_ () in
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
  let _, visit = browser_ () in
  snd (visit (paw_ ()) (doing (fun c -> ignore (put "user" "ada" c); ignore (Conn.fail ~error:"boom" c (Http.text ~status:500 ""))))) = None

let%test_unit "whoever changes the cookie has none" =
  List.iter (fun (what, paw) ->
      let jar, visit = browser_ () in
      ignore (visit paw (put "user" "ada"));
      jar := !jar ^ "x";
      check what (visit paw (look "user") = (None, None)))
    [ ("signed", paw_ ()); ("encrypted", paw_ ~encrypted:true ()) ]

let%test_unit "an encrypted one cannot be read, and one from before that still counts" =
  let jar, visit = browser_ () in
  ignore (visit (paw_ ()) (put "user" "ada"));
  let paw = paw_ ~encrypted:true () in
  check "a signed one" (fst (visit paw (look "user")) = Some "ada");
  ignore (visit paw (put "more" "x"));
  check "it is sealed now" (not (String.contains !jar '.'));
  check "and is the same" (fst (visit paw (look "user")) = Some "ada")

let%test_unit "a session ends after its time, and is renewed after half of it" =
  let at seconds = Printf.sprintf "_paw_session=%s" (Token.sign ~secret:secret_ (Printf.sprintf "_exp=%.0f&user=ada" (Unix.gettimeofday () +. seconds))) in
  let visit seconds = visitor_ ~cookie:(at seconds) () (paw_ ~lifetime:100. ()) (fun c -> (look "user" c, get_all c)) in
  check "it is over" (visit (-1.) = ((None, []), None));
  check "it is fresh" (visit 90. = ((Some "ada", [ ("user", "ada") ]), None));
  check "it is old" (match visit 10. with (Some "ada", _), Some _ -> true | _ -> false)

let counted_store () =
  let store = memory_store () and log = ref [] in
  let say what id = log := (what, id) :: !log in
  ({ load = store.load; save = (fun id data -> say "save" id; store.save id data); delete = (fun id -> say "delete" id; store.delete id) }, log)

let%test_unit "a store has the values, and the cookie a key" =
  let store, log = counted_store () in
  let paw = paw_ ~store () in
  let jar, visit = browser_ () in
  ignore (visit paw (look "user"));
  check "nothing for who only looks" (!log = []);
  ignore (visit paw (put "user" "ada"));
  let first = !jar and id = match !log with [ ("save", id) ] -> id | _ -> "" in
  check "saved" (store.load id = Some [ ("user", "ada") ]);
  ignore (visit paw (fun c -> ignore (set (renew c) "role" "admin"); None));
  let id' = match !log with ("save", id') :: ("delete", gone) :: _ when gone = id -> id' | _ -> "" in
  check "another key with the same values" (id' <> id && List.sort compare (Option.get (store.load id')) = [ ("role", "admin"); ("user", "ada") ]);
  check "whoever knows the old one has nothing" (fst (visitor_ ~cookie:first () paw (look "user")) = None);
  let last = !jar in
  let _, set = visit paw (fun c -> ignore (clear c); None) in
  check "the cookie goes" (!jar = "" && Hunt_unit.contains (Option.get set) "Max-Age=0");
  check "and what it was for" (List.hd !log = ("delete", id') && fst (visitor_ ~cookie:last () paw (look "user")) = None)

let%test_unit "a key from before it had a date still counts, and gets one" =
  let store = memory_store () in
  store.save "abc" [ ("user", "ada") ];
  let _, visit = browser_ ~cookie:("_paw_session=" ^ Token.sign ~secret:secret_ "abc") () in
  let said, set = visit (paw_ ~store ()) (look "user") in
  check "it does" (said = Some "ada" && set <> None && visit (paw_ ~store ()) (look "user") = (Some "ada", None))

let%test_unit "the store in memory forgets who does not come back" =
  let store = memory_store ~ttl:(-1.) () in
  for i = 1 to 5000 do store.save (string_of_int i) [] done;
  check "over" (store.load "5000" = None);
  let words = Obj.reachable_words (Obj.repr store) in
  check (Printf.sprintf "and gone (%d words)" words) (words < 40_000)

let%test_unit "the cookie is only for HTTPS where the visitor came with that" =
  let set ?scheme headers = let _, visit = browser_ ?scheme () in Option.get (snd (visit ~headers (paw_ ()) (put "user" "ada"))) in
  check "a proxy says so" (Hunt_unit.contains (set [ ("X-Forwarded-Proto", "https") ]) "; Secure");
  check "plain HTTP" (not (Hunt_unit.contains (set []) "; Secure"));
  check "over our own HTTPS, whatever the client says" (Hunt_unit.contains (set ~scheme:"https" [ ("X-Forwarded-Proto", "http") ]) "; Secure")

let%test_unit "what cannot work is told" =
  let raises f = match f () with _ -> false | exception (Invalid_argument _ | Failure _) -> true in
  check "a secret that can be guessed" (raises (fun () -> make ~secret:"tooshort" ()));
  check "no session here" (raises (fun () -> set (Conn.make (Http.make_request ~meth:GET ~path:"/" ())) "user" "ada"));
  check "more than has room in a cookie" (raises (fun () -> visitor_ () (paw_ ()) (put "text" (String.make 5000 'x'))));
  check "a store has room for it" (not (raises (fun () -> visitor_ () (paw_ ~store:(memory_store ()) ()) (put "text" (String.make 5000 'x')))))

let%test "the secret can be changed: what was signed with the one before still counts" =
  let before = "the-secret-of-last-year" and now = "the-secret-of-this-year" in
  let derived secret = Token.mac ~secret (Setting.owner () ^ "\000session") in
  let cookie = "_paw_session=" ^ Token.sign ~secret:(derived before) (encode ~until:(Unix.gettimeofday () +. 100.) [ ("user", "ada") ]) in
  let keys = { Secret.now = derived now; before = Some (derived before) } in
  let jar, visit = browser_ ~cookie () in
  let paw = with_keys (fun () -> keys) () in
  fst (visit paw (look "user")) = Some "ada" && (ignore (visit paw (put "more" "x")); Token.verify ~secret:keys.now (List.nth (String.split_on_char '=' !jar) 1) <> None)
