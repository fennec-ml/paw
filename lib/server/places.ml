(* The ports of a server, and what it says about them. *)

type listening = { addresses : string list; plain : string list; urls : (string * string) list }

let in_words { addresses; plain; urls } =
  let rec listed = function [] -> "" | [ one ] -> one | [ one; other ] -> one ^ " and " ^ other | one :: others -> one ^ ", " ^ listed others in
  let own address = List.exists ((fun own -> String.starts_with ~prefix:own address)) [ "127."; "[::1]"; "unix:" ] in
  (* the common port is the first one, at one address or several *)
  let port address = String.sub address (String.rindex address ':') (String.length address - String.rindex address ':') in
  let common = match addresses with [] -> [] | first :: _ -> List.filter (fun address -> port address = port first) addresses in
  String.concat ""
    [
      "serving ";
      (if urls = [] then "on " ^ listed addresses
       else listed (List.map (fun (name, url) -> name ^ " at " ^ url) urls) ^ ", and by host, as in production, at " ^ listed common);
      (if List.for_all own addresses then ", for this machine only" else "");
      (if plain = [] then "" else Printf.sprintf ". Who comes to %s with plain HTTP is sent there" (listed plain));
    ]

type t = Listener.t * Port_plan.t

let of_env ~dev ~tls entries =
  let ( let* ) = Result.bind in
  let* where = Listener.of_env ~dev in
  let* base = Listener.port ~dev ~tls in
  let* plan = Port_plan.of_base ~base ~count:(if dev && not (Listener.is_file where) then List.length entries else 0) in
  Ok (where, plan)

let urls ~tls (where, plan) entries =
  if Port_plan.count plan = 0 then [] else
  let url index = Printf.sprintf "%s://%s:%d" (if tls then "https" else "http") (Listener.host where) (Port_plan.endpoint_port plan ~index) in
  List.mapi (fun index (entry : _ Host_router.entry) -> (entry.name, url index)) entries

let%test "what a server tells: every address, in development where each endpoint is, and whether others can come" =
  in_words { addresses = [ "0.0.0.0:8080"; "[::]:8080" ]; plain = []; urls = [] } = "serving on 0.0.0.0:8080 and [::]:8080"
  && in_words { addresses = [ "0.0.0.0:443"; "[::]:443" ]; plain = [ "0.0.0.0:80"; "[::]:80" ]; urls = [] }
     = "serving on 0.0.0.0:443 and [::]:443. Who comes to 0.0.0.0:80 and [::]:80 with plain HTTP is sent there"
  && in_words { addresses = [ "127.0.0.1:8080" ]; plain = []; urls = [] } = "serving on 127.0.0.1:8080, for this machine only"
  && in_words { addresses = [ "127.0.0.1:4000"; "127.0.0.1:4001"; "127.0.0.1:4002" ]; plain = []; urls = [ ("web", "http://localhost:4001"); ("admin", "http://localhost:4002") ] }
     = "serving web at http://localhost:4001 and admin at http://localhost:4002, and by host, as in production, at 127.0.0.1:4000, for this machine only"
  && in_words { addresses = [ "0.0.0.0:4000"; "[::]:4000"; "0.0.0.0:4001"; "[::]:4001" ]; plain = []; urls = [ ("app", "http://localhost:4001") ] }
     = "serving app at http://localhost:4001, and by host, as in production, at 0.0.0.0:4000 and [::]:4000"
