(* Whole addresses of the app's own pages. *)

let table : (string * string) list Atomic.t = Atomic.make []
let register bases = Atomic.set table bases

let without_slash s = if String.ends_with ~suffix:"/" s then String.sub s 0 (String.length s - 1) else s

(* what the operator says comes before what the server knows of itself *)
let base ?endpoint () =
  let known = Atomic.get table in
  let first = Option.map fst (List.nth_opt known 0) in
  let name = if endpoint = None then first else endpoint in
  let said variable = Option.map without_slash (Option.bind (Setting.get variable) (fun url -> match String.trim url with "" -> None | url -> Some url)) in
  let own_variable name = "URL_" ^ String.map (function '-' -> '_' | letter -> Char.uppercase_ascii letter) name in
  let sources =
    [ (fun () -> Option.bind name (fun name -> said (own_variable name)));
      (fun () -> if name = first then said "URL" else None);
      (fun () -> Option.map without_slash (Option.bind name (fun name -> List.assoc_opt name known)));
      (fun () -> said "URL") ]
  in
  Option.value (List.find_map (fun source -> source ()) sources) ~default:"http://localhost"

let absolute ?endpoint path = base ?endpoint () ^ Paw_path.address (if String.starts_with ~prefix:"/" path then path else "/" ^ path)
