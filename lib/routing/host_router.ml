(* Which endpoints a host is for. A pattern is looked up as it is, so how many there are makes no difference: "admin.example.com" under that
   name, and "*.example.com" under ".example.com". *)

type 'ep entry = { name : string; patterns : Host_pattern.t list; ep : 'ep }

type 'ep t = {
  entries : 'ep entry list;
  by_name : (string, 'ep list) Hashtbl.t;  (* in the order of declaration *)
  for_all : 'ep list;
}

type error = Bad_name of string | Duplicate_name of string | No_patterns of string | Bad_pattern of string * string

let of_entries entries =
  let by_name = Hashtbl.create 16 and for_all = ref [] in
  let add ep = function
    | Host_pattern.Any -> for_all := ep :: !for_all
    | Exact name | Suffix name -> Hashtbl.replace by_name name (Option.value (Hashtbl.find_opt by_name name) ~default:[] @ [ ep ])
  in
  List.iter (fun entry -> List.iter (add entry.ep) entry.patterns) entries;
  { entries; by_name; for_all = List.rev !for_all }

let map f t = of_entries (List.map (fun entry -> { entry with ep = f entry.ep }) t.entries)
let entries t = t.entries

let build inputs =
  let parse (name, patterns, ep) =
    let is_name = name <> "" && not (String.exists (function ' ' | '=' | '\t' | '\n' -> true | _ -> false) name) in
    let patterns, wrong = List.partition_map (fun text -> match Host_pattern.of_string text with Ok it -> Either.Left it | Error why -> Right (Bad_pattern (name, why))) patterns in
    ({ name; patterns; ep }, (if is_name then [] else [ Bad_name name ]) @ (if patterns = [] && wrong = [] then [ No_patterns name ] else []) @ wrong)
  in
  let entries, wrong = List.split (List.map parse inputs) in
  let names = List.map (fun entry -> entry.name) entries in
  let twice = List.filter (fun name -> List.length (List.filter (String.equal name) names) > 1) (List.sort_uniq compare names) in
  match List.concat wrong @ List.map (fun name -> Duplicate_name name) twice with [] -> Ok (of_entries entries) | several -> Error several

(* the longest one first: for "a.b.c" those of "a.b.c" itself, of ".b.c", and of ".c" *)
let route_all t ~host =
  if Hashtbl.length t.by_name = 0 then t.for_all
  else begin
    let host = Host_pattern.normalize host in
    let rec below from =
      match String.index_from_opt host from '.' with
      | None -> t.for_all
      | Some at -> (
        let shorter = below (at + 1) in
        match Hashtbl.find_opt t.by_name (String.sub host at (String.length host - at)) with Some found -> found @ shorter | None -> shorter)
    in
    (* a name has to stand before the dot *)
    let suffixes = if String.length host > 1 then below 1 else t.for_all in
    match Hashtbl.find_opt t.by_name host with Some found when host <> "" && host.[0] <> '.' -> found @ suffixes | _ -> suffixes
  end

let route t ~host = match route_all t ~host with first :: _ -> Some first | [] -> None

let describe_error = function
  | Bad_name name -> Printf.sprintf "endpoint name %S is empty or contains whitespace/'='" name
  | Duplicate_name name -> Printf.sprintf "two endpoints share the name %S" name
  | No_patterns name -> Printf.sprintf "endpoint %S declares no host patterns" name
  | Bad_pattern (name, why) -> Printf.sprintf "endpoint %S: %s" name why

let describe_errors several = String.concat "\n" (List.map describe_error several)
