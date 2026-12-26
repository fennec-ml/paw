(* The password that a browser asks for by itself (RFC 7617). *)

let name : string Assigns.key = Assigns.key "paw.basic_auth"

let credentials c =
  match Conn.req_header c "authorization" with
  | Some value when String.length value > 6 && Headers.ci_equal (String.sub value 0 6) "basic " -> (
    match Base64.decode (String.trim (String.sub value 6 (String.length value - 6))) with
    | Ok both -> Option.map (fun at -> (String.sub both 0 at, String.sub both (at + 1) (String.length both - at - 1))) (String.index_opt both ':')
    | Error _ -> None)
  | _ -> None

let verified ~verify ?(realm = "Restricted") () : Pipeline.t =
 fun c ->
  match credentials c with
  | Some (username, password) when verify ~username ~password -> Conn.assign c name username
  | _ -> Challenge.answer "Basic" ~realm c

let make ~username ~password =
  (* both are looked at, whatever the first one says *)
  verified ~verify:(fun ~username:one ~password:other ->
      let its_name = Token.same one username and its_password = Token.same other password in
      its_name && its_password)

let%fixture req ?(headers = []) path = Http.make_request ~meth:Http.GET ~path ~headers ()
let%fixture resp_of c = Option.value (Conn.resp c) ~default:(Http.text ~status:404 "")

let%test "correct credentials decline (pass through)" =
  let ba = make ~username:"user" ~password:"pass" () in
  let auth = "Basic " ^ Base64.encode_string "user:pass" in
  let c_ok = ba (Conn.make (req ~headers:[ ("authorization", auth) ] "/")) in
  not (Conn.answered c_ok)

let%test "missing auth -> 401" =
  let ba = make ~username:"user" ~password:"pass" () in
  let c_no = ba (Conn.make (req "/")) in
  (resp_of c_no).Http.status = 401

let%test_unit "401 carries a challenge" =
  let ba = make ~username:"user" ~password:"pass" () in
  let c_no = ba (Conn.make (req "/")) in
  Hunt_unit.check "www-authenticate present" (Headers.mem (resp_of c_no).Http.headers "www-authenticate")

let%test "wrong password -> 401" =
  let ba = make ~username:"user" ~password:"pass" () in
  let bad = "Basic " ^ Base64.encode_string "user:wrong" in
  (resp_of (ba (Conn.make (req ~headers:[ ("authorization", bad) ] "/")))).Http.status = 401

let%test "lowercase scheme accepted (RFC 7617)" =
  let ba = make ~username:"user" ~password:"pass" () in
  let auth_lc = "basic " ^ Base64.encode_string "user:pass" in
  not (Conn.answered (ba (Conn.make (req ~headers:[ ("authorization", auth_lc) ] "/"))))

let username c = Conn.get c name
let%test "one of several people, and the handler knows who" =
  let people = verified ~verify:(fun ~username ~password -> List.mem (username, password) [ ("ada", "1:2"); ("bob", "3") ]) () in
  let come who = people (Conn.make (req ~headers:[ ("authorization", "Basic " ^ Base64.encode_string who) ] "/")) in
  username (come "ada:1:2") = Some "ada" && username (come "bob:3") = Some "bob" && List.for_all (fun who -> (resp_of (come who)).Http.status = 401) [ "ada:3"; "bob"; "" ]
