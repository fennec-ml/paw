(* Places. *)
open Places

let%test "what a server tells: every address, in development where each endpoint is, and whether others can come" =
  in_words { addresses = [ "0.0.0.0:8080"; "[::]:8080" ]; plain = []; urls = [] } = "serving on 0.0.0.0:8080 and [::]:8080"
  && in_words { addresses = [ "0.0.0.0:443"; "[::]:443" ]; plain = [ "0.0.0.0:80"; "[::]:80" ]; urls = [] }
     = "serving on 0.0.0.0:443 and [::]:443. Who comes to 0.0.0.0:80 and [::]:80 with plain HTTP is sent there"
  && in_words { addresses = [ "127.0.0.1:8080" ]; plain = []; urls = [] } = "serving on 127.0.0.1:8080, for this machine only"
  && in_words { addresses = [ "127.0.0.1:4000"; "127.0.0.1:4001"; "127.0.0.1:4002" ]; plain = []; urls = [ ("web", "http://localhost:4001"); ("admin", "http://localhost:4002") ] }
     = "serving web at http://localhost:4001 and admin at http://localhost:4002, and by host, as in production, at 127.0.0.1:4000, for this machine only"
  && in_words { addresses = [ "0.0.0.0:4000"; "[::]:4000"; "0.0.0.0:4001"; "[::]:4001" ]; plain = []; urls = [ ("app", "http://localhost:4001") ] }
     = "serving app at http://localhost:4001, and by host, as in production, at 0.0.0.0:4000 and [::]:4000"
