(* Tls_flow, against the engine of the client itself: what it says is taken apart by the library, and by nothing of ours. *)

module Engine = Paw_tls.Engine

let versions = [ (`TLS_1_2, `TLS_1_2); (`TLS_1_3, `TLS_1_3) ]
let ciphers = Paw_tls.Config.Ciphers.default
let ok = function Ok it -> it | Error (`Msg why) -> failwith why

let signed_by_itself key =
  let name = Common_name.subject "localhost" in
  let request = ok (X509.Signing_request.create name key) in
  Result.get_ok (X509.Signing_request.sign request ~valid_from:Ptime.epoch ~valid_until:(Option.get (Ptime.of_date (2099, 1, 1))) key name)

(* Both engines, when they have come to an agreement. The server decides, by its own order, so the one that is wanted is its first. *)
let agreed ~version ~key ~cipher =
  let certificates = `Single ([ signed_by_itself key ], key) in
  let config = ok (Paw_tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ~version ()) in
  let mine = ok (Paw_tls.Config.server ~ciphers:(cipher :: List.filter (( <> ) cipher) ciphers) ~certificates ()) in
  let hear state words =
    match Engine.handle_tls state words with Ok (state, _, `Response said, _) -> (state, said) | Error (why, _) -> failwith (Engine.string_of_failure why)
  in
  let client, hello = Engine.client config in
  let rec go client server to_server =
    match to_server with
    | None -> (client, server)
    | Some words -> (
      let server, said = hear server words in
      match said with None -> (client, server) | Some said -> let client, to_server = hear client said in go client server to_server)
  in
  go client (Engine.server mine) (Some hello)

let heard client words = match Engine.handle_tls client words with Ok (client, _, _, `Data data) -> (client, Option.value data ~default:"") | Error _ -> failwith "refused"

let%test_unit "what is sealed into a buffer is what the client reads, with every cipher, in any pieces" =
  Mirage_crypto_rng_unix.use_default ();
  let keys = [ X509.Private_key.generate `P256; X509.Private_key.generate ~bits:2048 `RSA ] in
  let sealed = ref [] in
  let text = String.init 100_000 (fun i -> Char.chr (i * 31 mod 251)) in
  let check version key cipher =
      let client, server = agreed ~version ~key ~cipher in
      let chosen = match Engine.epoch server with Ok epoch -> epoch.ciphersuite | Error () -> failwith "they did not come to an end" in
      let send (client, server) (len, n, room) =
        let first = Bytes.of_string (String.sub text 7 len) and rest = String.sub text 1000 n and out = Bytes.make room '.' in
        let rec from client server sent =
          if sent = len + n then (client, server)
          else
            match Engine.send_application_data_into server first ~len rest ~from:sent out with
            | `Not_this_way -> (client, server)
            | `Sealed (_, now, _) when now = sent -> failwith "it does not go on"
            | `Sealed (server, now, used) ->
              if not (List.mem chosen !sealed) then sealed := chosen :: !sealed;
              let client, data = heard client (Bytes.sub_string out 0 used) in
              Hunt_unit.check "the same" (data = String.sub (Bytes.to_string first ^ rest) sent (now - sent));
              from client server now
        in
        from client server 0
      in
      ignore
        (List.fold_left send (client, server)
           [ (1, 0, 70_000); (0, 1, 70_000); (200, 13, 70_000); (0, 16_384, 70_000); (1, 16_384, 16_413); (900, 70_000, 65_652); (16_384, 16_384, 20_000); (16_385, 0, 70_000); (40_000, 0, 70_000); (17_000, 3, 70_000);
             (50_000, 40_000, 65_652) ])
  in
  List.iter (fun version -> List.iter (fun key -> List.iter (check version key) ciphers) keys) versions;
  let is_new one = match Paw_tls.Ciphersuite.ciphersuite_privprot one with `AEAD _ -> true | _ -> false in
  Hunt_unit.check_eq "each of the ciphers was tried" ~expected:(List.length (List.filter is_new ciphers)) ~got:(List.length !sealed)
