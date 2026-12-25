(* Url. *)
open Url

let with_env vars test =
  let before = Atomic.get table in
  Fun.protect ~finally:(fun () -> Atomic.set table before) (fun () -> Support.with_env vars test)

let%test "registered bases resolve per endpoint; the primary is the default" =
  with_env [ ("PAW_URL", ""); ("PAW_URL_WEB", ""); ("PAW_URL_ADMIN", "") ] @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("admin", "http://localhost:9135/") ];
  absolute "/orders/1" = "http://localhost:9134/orders/1"
  && absolute "/tags/gr\195\188n?q=a b" = "http://localhost:9134/tags/gr%C3%BCn?q=a%20b"
  && absolute ~endpoint:"admin" "stock" = "http://localhost:9135/stock"
  && base ~endpoint:"nope" () = "http://localhost"

let%test "PAW_URL_<NAME> wins; PAW_URL speaks for the primary only" =
  with_env [ ("PAW_URL", "https://shop.example/"); ("PAW_URL_BACK_ROOM", "https://admin.example"); ("PAW_URL_WEB", "") ]
  @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("back-room", "http://localhost:9135"); ("api", "http://localhost:9136") ];
  base () = "https://shop.example"
  && base ~endpoint:"back-room" () = "https://admin.example"
  && base ~endpoint:"api" () = "http://localhost:9136"
