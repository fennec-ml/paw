(* Origin. *)
open Origin

let%test "its host" =
  List.map host [ "https://App.example.com:8443"; "http://[::1]:3000"; "capacitor://localhost"; "null"; "" ]
  = [ Some "app.example.com"; Some "[::1]"; Some "localhost"; None; None ]

let%test "among those that are named" =
  let ours = List.map rule [ "*.example.com"; "localhost" ] in
  List.for_all (is_among ours) [ "https://a.example.com"; "https://a.b.example.com:1"; "http://localhost:3000" ]
  && not (List.exists (is_among ours) [ "https://example.com"; "https://a.example.com.evil.com"; "https://evil.com/a.example.com"; "null"; "" ])
  && List.for_all (is_among [ Host Any ]) [ "https://evil.com"; "null" ]

let%test "one place alone" =
  let ours = [ rule "https://App.example.com" ] in
  is_among ours "https://app.example.com" && not (List.exists (is_among ours) [ "http://app.example.com"; "https://app.example.com:8443"; "null" ])
