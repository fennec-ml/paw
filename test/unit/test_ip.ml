(* Ip. *)
open Ip

let%test_unit "a range has the addresses that begin with its bits" =
  let check rule yes no =
    let within = within [ range rule ] in
    List.iter (fun ip -> Hunt_unit.check (ip ^ " is in " ^ rule) (within ip)) yes;
    List.iter (fun ip -> Hunt_unit.check (ip ^ " is not in " ^ rule) (not (within ip))) no
  in
  check "10.0.0.0/8" [ "10.0.0.0"; "10.255.3.9" ] [ "11.0.0.0"; "::a00:1"; "unknown"; "" ];
  check "192.168.1.128/25" [ "192.168.1.200" ] [ "192.168.1.5" ];
  check "203.0.113.7" [ "203.0.113.7"; "::ffff:203.0.113.7" ] [ "203.0.113.8" ];
  check "0.0.0.0/0" [ "8.8.8.8" ] [ "2001:db8::1" ];
  check "2001:db8::/32" [ "2001:db8::1"; "2001:0DB8:ffff:0:0:0:0:1" ] [ "2001:db9::1"; "32.1.13.184" ];
  check "2001:db8:0:8000::/49" [ "2001:db8:0:8001::1" ] [ "2001:db8:0:7fff::1" ];
  check "::1" [ "::1"; "0:0:0:0:0:0:0:1" ] [ "::2"; "127.0.0.1" ]

let%test_unit "what is no range is refused when it is made" =
  let is_refused text = Hunt_unit.check_raises (Printf.sprintf "%S" text) (function Invalid_argument _ -> true | _ -> false) (fun () -> range text) in
  List.iter is_refused
    [ ""; "10.0.0"; "10.0.0.0/33"; "10.0.0.0/-1"; "10.0.0.0/"; "10.0.0.0/8/8"; "example.com"; "2001:db8::/129"; "300.1.1.1" ]

let%test_unit "what everybody can call, and what only those can who stand in the same network" =
  let is text = match bytes text with Some bytes -> is_public (Eio.Net.Ipaddr.of_raw bytes) | None -> invalid_arg text in
  List.iter (fun ip -> Hunt_unit.check (ip ^ " is public") (is ip)) [ "8.8.8.8"; "172.32.0.1"; "100.128.0.1"; "2606:4700::1111"; "64:ff9b::808:808"; "::ffff:8.8.8.8" ];
  List.iter (fun ip -> Hunt_unit.check (ip ^ " is not") (not (is ip)))
    [ "127.0.0.1"; "10.1.2.3"; "172.16.0.1"; "192.168.1.1"; "169.254.169.254"; "100.64.0.1"; "0.0.0.0"; "224.0.0.1"; "255.255.255.255"; "::1"; "::";
      "::ffff:10.0.0.1"; "::10.0.0.1"; "fe80::1"; "fd00:ec2::254"; "ff02::1"; "64:ff9b::a9fe:a9fe"; "2002:a00:1::"; "2001:0:1::1" ]

let%test "whoever has a whole network of addresses counts once" =
  counts_as "2001:db8:1:2:3:4:5:6" = "2001:db8:1:2::/64"
  && counts_as "2001:db8:1:2::1" = "2001:db8:1:2::/64"
  && counts_as "2001:db8:1:3::1" <> "2001:db8:1:2::/64"
  && List.map counts_as [ "203.0.113.7"; "::ffff:203.0.113.7"; "somebody:else" ] = [ "203.0.113.7"; "203.0.113.7"; "somebody:else" ]
