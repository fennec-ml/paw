(* Values of any type, each under a key that knows its type. A request has a handful of them, so a list is the fastest. *)

type 'a key = { id : 'a Type.Id.t; name : string }
type binding = Binding : 'a Type.Id.t * 'a -> binding
type t = binding list

let empty = []
let key name = { id = Type.Id.make (); name }
let name key = key.name

let rec get : type a. t -> a key -> a option =
 fun all key ->
  match all with
  | [] -> None
  | Binding (id, value) :: rest -> ( match Type.Id.provably_equal id key.id with Some Equal -> Some value | None -> get rest key)

let%test "absent key" =
  let a = empty in
  get a (key "missing" : float key) = None

let mem all key = Option.is_some (get all key)
let set all key value = Binding (key.id, value) :: (if mem all key then List.filter (fun (Binding (id, _)) -> Option.is_none (Type.Id.provably_equal id key.id)) all else all)
let%test "get user" =
  let user : string key = key "user" in
  let a = set empty user "ada" in
  get a user = Some "ada"

let%test "get count" =
  let count : int key = key "count" in
  let a = set empty count 42 in
  get a count = Some 42

let%test "distinct keys same name/type" =
  let user : string key = key "user" in
  let a = set empty user "ada" in
  let user2 : string key = key "user" in
  get a user2 = None

let%test "set replaces" =
  let count : int key = key "count" in
  let a = set (set empty count 42) count 7 in
  get a count = Some 7

let%test "mem true" =
  let user : string key = key "user" in
  let a = set empty user "ada" in
  mem a user

let%test "mem false" =
  let user : string key = key "user" in
  let a = set empty user "ada" in
  let user2 : string key = key "user" in
  not (mem a user2)

let get_exn all key = match get all key with Some value -> value | None -> invalid_arg ("Assigns.get_exn: missing " ^ key.name)
let%test_unit "get_exn" =
  let user : string key = key "user" in
  let a = set empty user "ada" in
  Hunt_unit.check_eq "get_exn" ~expected:"ada" ~got:(get_exn a user)
