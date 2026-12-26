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

let%fixture with_env vars test =
  let before = Atomic.get table in
  Fun.protect ~finally:(fun () -> Atomic.set table before) (fun () -> Hunt_unit.with_env vars test)

let%test "PAW_URL_<NAME> wins; PAW_URL speaks for the primary only" =
  with_env [ ("PAW_URL", "https://shop.example/"); ("PAW_URL_BACK_ROOM", "https://admin.example"); ("PAW_URL_WEB", "") ]
  @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("back-room", "http://localhost:9135"); ("api", "http://localhost:9136") ];
  base () = "https://shop.example"
  && base ~endpoint:"back-room" () = "https://admin.example"
  && base ~endpoint:"api" () = "http://localhost:9136"

let absolute ?endpoint path = base ?endpoint () ^ Path.address (if String.starts_with ~prefix:"/" path then path else "/" ^ path)
let%test "registered bases resolve per endpoint; the primary is the default" =
  with_env [ ("PAW_URL", ""); ("PAW_URL_WEB", ""); ("PAW_URL_ADMIN", "") ] @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("admin", "http://localhost:9135/") ];
  absolute "/orders/1" = "http://localhost:9134/orders/1"
  && absolute "/tags/gr\195\188n?q=a b" = "http://localhost:9134/tags/gr%C3%BCn?q=a%20b"
  && absolute ~endpoint:"admin" "stock" = "http://localhost:9135/stock"
  && base ~endpoint:"nope" () = "http://localhost"
