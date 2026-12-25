(* Common_name. *)
open Common_name

let%test "the subject has the name" =
  String.ends_with ~suffix:"CN=example.com" (Format.asprintf "%a" X509.Distinguished_name.pp (subject "example.com"))

let%test "and none that is too long for it" =
  let of_length n = X509.Distinguished_name.equal (subject (String.make n 'a')) [] in
  (of_length 64, of_length 65) = (false, true)
