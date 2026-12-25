(* Basic_auth. *)
open Basic_auth

module H_ = Http
module Headers_ = Headers
let req_ ?(headers = []) path = H_.make_request ~meth:H_.GET ~path ~headers ()
let resp_of_ c = Option.value (Conn.resp c) ~default:(H_.text ~status:404 "")

let%test "correct credentials decline (pass through)" =
  let ba = make ~username:"user" ~password:"pass" () in
  let auth = "Basic " ^ Base64.encode_string "user:pass" in
  let c_ok = ba (Conn.make (req_ ~headers:[ ("authorization", auth) ] "/")) in
  not (Conn.answered c_ok)

let%test "missing auth -> 401" =
  let ba = make ~username:"user" ~password:"pass" () in
  let c_no = ba (Conn.make (req_ "/")) in
  (resp_of_ c_no).H_.status = 401

let%test_unit "401 carries a challenge" =
  let ba = make ~username:"user" ~password:"pass" () in
  let c_no = ba (Conn.make (req_ "/")) in
  Hunt_unit.check "www-authenticate present" (Headers_.mem (resp_of_ c_no).H_.headers "www-authenticate")

let%test "wrong password -> 401" =
  let ba = make ~username:"user" ~password:"pass" () in
  let bad = "Basic " ^ Base64.encode_string "user:wrong" in
  (resp_of_ (ba (Conn.make (req_ ~headers:[ ("authorization", bad) ] "/")))).H_.status = 401

let%test "lowercase scheme accepted (RFC 7617)" =
  let ba = make ~username:"user" ~password:"pass" () in
  let auth_lc = "basic " ^ Base64.encode_string "user:pass" in
  not (Conn.answered (ba (Conn.make (req_ ~headers:[ ("authorization", auth_lc) ] "/"))))

let%test "one of several people, and the handler knows who" =
  let people = verified ~verify:(fun ~username ~password -> List.mem (username, password) [ ("ada", "1:2"); ("bob", "3") ]) () in
  let come who = people (Conn.make (req_ ~headers:[ ("authorization", "Basic " ^ Base64.encode_string who) ] "/")) in
  username (come "ada:1:2") = Some "ada" && username (come "bob:3") = Some "bob" && List.for_all (fun who -> (resp_of_ (come who)).H_.status = 401) [ "ada:3"; "bob"; "" ]
