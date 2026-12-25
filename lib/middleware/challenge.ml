(* Who has to say who they are is told in which way (RFC 9110 §11.6.1). *)

let answer scheme ~realm c =
  let quoted = String.concat "" (List.map (function ('"' | '\\') as letter -> Printf.sprintf "\\%c" letter | letter -> String.make 1 letter) (List.of_seq (String.to_seq realm))) in
  Conn.text ~status:401 ~headers:[ ("WWW-Authenticate", Printf.sprintf {|%s realm="%s"|} scheme quoted) ] c "Unauthorized"
