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

let mem all key = Option.is_some (get all key)
let set all key value = Binding (key.id, value) :: (if mem all key then List.filter (fun (Binding (id, _)) -> Option.is_none (Type.Id.provably_equal id key.id)) all else all)
let get_exn all key = match get all key with Some value -> value | None -> invalid_arg ("Assigns.get_exn: missing " ^ key.name)
