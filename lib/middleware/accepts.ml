(* Content-negotiation guard: 406 the request unless its [Accept] header accepts one of the media
   types this endpoint serves (Plug's [:accepts]). A missing/empty [Accept] means "no preference" and
   passes. Matching is by media range — ["*/*"] and ["type/*"] count, and an explicit [q=0] refuses a
   range. Only parses when an [Accept] header is present, and only on the endpoint that mounts it. *)

let split_media s =
  match String.index_opt s '/' with
  | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | None -> (s, "")

(* does media range [range] (e.g. ["application/*"]) cover the concrete type [offered]? *)
let range_accepts range offered =
  let rt, rs = split_media range and ot, os = split_media offered in
  (rt = "*" || rt = ot) && (rs = "*" || rs = os)

let make (offered : string list) : Pipeline.t =
 fun c ->
  match Conn.req_header c "accept" with
  | None | Some "" -> c (* no preference → serve it *)
  | Some accept ->
    (* one [Accept] entry like ["application/json;q=0.9"]: take the media range, honour an explicit q=0 *)
    let entry_ok entry =
      match String.split_on_char ';' entry with
      | [] -> false
      | mr :: params ->
        let mr = String.trim mr in
        let refused = List.exists (fun p -> match String.split_on_char '=' (String.trim p) with [ "q"; v ] -> ( match float_of_string_opt (String.trim v) with Some q -> q <= 0. | None -> false) | _ -> false) params in
        (not refused) && List.exists (range_accepts mr) offered
    in
    if List.exists entry_ok (String.split_on_char ',' accept) then c else Conn.text ~status:406 c "Not Acceptable"
