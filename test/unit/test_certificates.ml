(* Certificates. *)
open Certificates

let times orders = List.map (fun (_, at) -> Float.round at) orders

let days = 86400.

(* what an authority gives now, for so long *)
let given_ ~now ?(lasts = 90. *. days) name =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate `P256 and subject = Common_name.subject name in
  let request = Result.get_ok (X509.Signing_request.create subject key) in
  let extensions = X509.Extension.(singleton Subject_alt_name (false, X509.General_name.(singleton DNS [ name ]))) in
  let time at = Option.get (Ptime.of_float_s (Float.of_int (int_of_float at))) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(time now) ~valid_until:(time (now +. lasts)) ~extensions key subject) in
  X509.Private_key.encode_pem key ^ X509.Certificate.encode_pem certificate

(* A server that runs for so long. Its orders are answered by [authority]; it gives the times of these, and what the log has. [meanwhile]
   gets the certificates. *)
let lives_ ?(store = Cert_store.memory ()) ?on_demand ?(names = [ "a.test" ]) ~for_ ~authority meanwhile =
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now ->
  let orders = ref [] and log = ref [] in
  let order ~show name = orders := (name, now ()) :: !orders; authority ~now ~sleep ~show name in
  Eio.Switch.run (fun sw ->
      let t = make ~now ~sleep ~tell:(fun line -> log := line :: !log) ~store ~order ?on_demand names in
      keep ~sw t;
      meanwhile t ~sleep;
      sleep for_);
  (List.rev !orders, List.rev !log)

let gives_ ?lasts () ~now ~sleep:_ ~show:_ name = Ok (given_ ~now:(now ()) ?lasts name)
let refuses_ ?again_in ?(checked = false) () ~now:_ ~sleep:_ ~show:_ _ = Error { Acme_client.why = "no such name"; checked; again_in }
let nothing_ _ ~sleep:_ = ()
let same_ one other = match (one, other) with Some one, Some other -> one == other | _ -> false
let%test "each is ordered at once, and anew when a third of its time is left, whether it has ninety days or six" =
  let after lasts for_ = times (fst (lives_ ~for_ ~authority:(gives_ ~lasts ()) nothing_)) in
  after (90. *. days) (130. *. days) = [ 0.; 60. *. days; 120. *. days ] && after (6. *. days) (9. *. days) = [ 0.; 4. *. days; 8. *. days ]

let%test_unit "one that cannot be had is tried again after a while, a longer one each time, and the log says why" =
  let orders, log = lives_ ~for_:(3. *. hour) ~authority:(refuses_ ()) nothing_ in
  Hunt_unit.check "the times" (times orders = [ 0.; 30.; 90.; 210.; 450.; 930.; 1890.; 3810.; 7410. ]);
  Hunt_unit.check "the log"
    (List.filteri (fun i _ -> i < 3) log
    = [
        "a.test has no certificate yet, and nobody gets an answer there until one has come. It is being ordered";
        "no certificate for a.test yet, the next try is in 30 s: no such name"; "no certificate for a.test yet, the next try is in 60 s: no such name";
      ])

let%test_unit "no more checks fail within an hour than the authority allows, by all who have the same store, however often they begin" =
  let store = Cert_store.memory () in
  let orders, log = lives_ ~store ~for_:(2. *. hour) ~authority:(refuses_ ~checked:true ()) nothing_ in
  Hunt_unit.check "five, and the next an hour after the first" (times orders = [ 0.; 30.; 90.; 210.; 450.; 3600.; 5520. ]);
  Hunt_unit.check "the log says so" (List.exists (fun line -> Hunt_unit.contains line "5 checks have failed within an hour") log);
  (* the clock of a test begins at 0 each time, and these have failed just before *)
  store.put "a.test.failed" "0\n0\n0\n0\n0";
  Hunt_unit.check "a new one waits, too" (times (fst (lives_ ~store ~for_:(1.1 *. hour) ~authority:(gives_ ()) nothing_)) = [ 3600. ]);
  Hunt_unit.check "nothing of that is kept when it is long ago" (store.get "a.test.failed" = None)

let%test "an authority that wants to be left alone for a while is" =
  times (fst (lives_ ~for_:(5. *. hour) ~authority:(refuses_ ~again_in:7200. ()) nothing_)) = [ 0.; 7200.; 14400. ]

let%test_unit "a name that cannot be had, or takes its time, holds up no other one" =
  let authority ~now ~sleep ~show = function "slow.test" -> Eio.Fiber.await_cancel () | "wrong.test" -> refuses_ () ~now ~sleep ~show "" | name -> gives_ () ~now ~sleep ~show name in
  let served t ~sleep =
    sleep 1.;
    Hunt_unit.check "the third" (certificate t (Some "a.test") <> None);
    Hunt_unit.check "who wants none, or one that is unknown, gets the first there is"
      (same_ (certificate t None) (certificate t (Some "a.test")) && same_ (certificate t (Some "x.test")) (certificate t (Some "a.test")));
    Hunt_unit.check "but not in place of one that it lacks" (certificate t (Some "wrong.test") = None)
  in
  ignore (lives_ ~names:[ "slow.test"; "wrong.test"; "a.test" ] ~for_:0. ~authority served)

let%test_unit "of two with the same store one orders, and both have it; one that begins later has it at once" =
  let store = Cert_store.memory () in
  let slowly ~now ~sleep ~show name = sleep 3.; gives_ () ~now ~sleep ~show name in
  let both t ~sleep =
    let other = make ~now:t.now ~sleep ~tell:ignore ~store ~order:(fun ~show:_ _ -> failwith "a second order") [ "a.test" ] in
    Eio.Switch.run (fun sw -> keep ~sw other; Hunt_unit.check "the other one" (certificate other (Some "a.test") <> None))
  in
  let orders, _ = lives_ ~store ~for_:1. ~authority:slowly both in
  Hunt_unit.check "one order" (times orders = [ 0. ]);
  let orders, log = lives_ ~store ~for_:1. ~authority:(refuses_ ()) (fun t ~sleep:_ -> Hunt_unit.check "at once" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "no order" (orders = [] && log = [ "a.test has a certificate until 1970-04-01" ])

let%test_unit "whoever comes for a name that the app approves of waits for its certificate, which is kept up from then on" =
  let store = Cert_store.memory () and approved = ref [ "b.test" ] in
  let on_demand name = List.mem name !approved in
  let slowly ~now ~sleep ~show name = sleep 5.; gives_ () ~now ~sleep ~show name in
  let comes t ~sleep =
    Hunt_unit.check "one of no name that is approved" (certificate t (Some "c.test") = None && certificate t (Some "no host") = None && certificate t None = None);
    let both = Eio.Fiber.pair (fun () -> certificate t (Some "B.test")) (fun () -> certificate t (Some "b.test")) in
    Hunt_unit.check "two at the same moment" (fst both <> None && snd both <> None);
    sleep (70. *. days);
    approved := [];
    sleep (70. *. days);
    Hunt_unit.check "not after the app has changed its mind" (certificate t (Some "b.test") = None)
  in
  let orders, _ = lives_ ~store ~names:[] ~on_demand ~for_:0. ~authority:slowly comes in
  Hunt_unit.check "one order for both, and the next in time" (List.map fst orders = [ "b.test"; "b.test" ] && Float.abs ((snd (List.nth orders 1) /. days) -. 60.) < 0.01);
  (* a server that begins anew has the one from the store, which has to be kept up as well *)
  approved := [ "b.test" ];
  store.put "b.test.pem" (given_ ~now:0. "b.test");
  let orders, _ = lives_ ~store ~names:[] ~on_demand ~for_:(61. *. days) ~authority:(gives_ ()) (fun t ~sleep:_ -> Hunt_unit.check "at once" (certificate t (Some "b.test") <> None)) in
  Hunt_unit.check "and again in time" (times orders = [ 60. *. days ])

let%test_unit "one that has failed for somebody is not ordered again until its pause is over and somebody comes again" =
  let on_demand _ = true in
  let comes t ~sleep =
    let has_none () = certificate t (Some "b.test") = None in
    Hunt_unit.check "none" (has_none () && has_none ());
    sleep 31.;
    Hunt_unit.check "none again" (has_none ())
  in
  let orders, _ = lives_ ~names:[] ~on_demand ~for_:hour ~authority:(refuses_ ()) comes in
  Hunt_unit.check "two orders" (times orders = [ 0.; 31. ])

let%test_unit "what proves a name can be seen while it is ordered, by all who have the store, and with its token alone" =
  let store = Cert_store.memory () in
  let shows ~now ~sleep ~show name = show "token.thumb"; sleep 2.; gives_ () ~now ~sleep ~show name in
  let looks t ~sleep =
    let elsewhere = make ~now:t.now ~sleep ~tell:ignore ~store ~order:(fun ~show:_ _ -> assert false) [] in
    let seen t = List.map (fun (host, token) -> proof t ~host ~token <> None) [ ("a.test", "token"); ("a.test", "toke"); ("a.test", ""); ("b.test", "token") ] in
    sleep 1.;
    Hunt_unit.check "meanwhile" (seen t = [ true; false; false; false ] && seen elsewhere = seen t);
    sleep 2.;
    Hunt_unit.check "and not after it" (seen t = [ false; false; false; false ])
  in
  ignore (lives_ ~store ~for_:0. ~authority:shows looks)

let%test "a store that an app has made is only asked for names of hosts, whatever somebody writes into a request" =
  let asked = ref [] in
  let store = { (Cert_store.memory ()) with get = (fun key -> asked := key :: !asked; None) } in
  let looks t ~sleep:_ =
    asked := [];
    List.iter (fun host -> ignore (proof t ~host ~token:"token")) [ ""; "."; "../../account"; "a.test/../b"; "a b"; "x'; drop table"; "*.a.test"; "a\000b"; String.make 300 'a'; "A.test" ]
  in
  ignore (lives_ ~store ~names:[] ~for_:0. ~authority:(gives_ ()) looks);
  !asked = [ "a.test.challenge" ]

let%test_unit "a wildcard is for all names right below it" =
  let below t ~sleep =
    sleep 1.;
    let its_own = certificate t (Some "b.a.test") and of_all = certificate t (Some "x.a.test") in
    Hunt_unit.check "x has the one of all" (same_ of_all (known t "*.a.test" |> Fun.flip Option.bind (fun site -> site.held) |> Option.map (fun held -> held.config)));
    Hunt_unit.check "b its own" (its_own <> None && not (same_ its_own of_all));
    Hunt_unit.check "and one further below has neither, but the first" (same_ (certificate t (Some "y.x.a.test")) its_own)
  in
  ignore (lives_ ~names:[ "b.a.test"; "*.a.test" ] ~for_:0. ~authority:(gives_ ()) below)

let%test_unit "a name and all below it are proven at the same place, so these two are ordered one after the other, and others beside them" =
  let at_work = Hashtbl.create 4 and most = Hashtbl.create 4 in
  let add table key n = Hashtbl.replace table key (n + Option.value (Hashtbl.find_opt table key) ~default:0) in
  let authority ~now ~sleep ~show name =
    let place = below name in
    add at_work place 1;
    Hashtbl.replace most place (max (Hashtbl.find at_work place) (Option.value (Hashtbl.find_opt most place) ~default:0));
    sleep 20.;
    add at_work place (-1);
    gives_ () ~now ~sleep ~show name
  in
  let orders, _ = lives_ ~names:[ "a.test"; "*.a.test"; "b.test" ] ~for_:60. ~authority nothing_ in
  Hunt_unit.check "all of them" (List.length orders = 3);
  Hunt_unit.check "one at a time for each place" (Hashtbl.find most "a.test" = 1);
  Hunt_unit.check "and not one after the other for all" (List.assoc "b.test" orders = 0.)

let%test_unit "whoever comes while it is tried again waits as well" =
  let tries = ref 0 in
  let second ~now ~sleep ~show name = incr tries; sleep 5.; if !tries = 1 then refuses_ () ~now ~sleep ~show name else gives_ () ~now ~sleep ~show name in
  let comes t ~sleep =
    sleep 6.;
    Hunt_unit.check "nobody waits for a pause" (certificate t (Some "a.test") = None);
    sleep 30.;
    Hunt_unit.check "but for an order" (certificate t (Some "a.test") <> None)
  in
  ignore (lives_ ~for_:0. ~authority:second comes)

let%test_unit "two that come for a new name at the same moment are one wish, also when the app takes longer to say yes to one of them" =
  let asked = ref 0 and looks = ref 0 in
  let store = Cert_store.memory () in
  let counted = { store with get = (fun key -> if key = "b.test.pem" then incr looks; store.get key) } in
  let comes t ~sleep =
    let one, other = Eio.Fiber.pair (fun () -> certificate t (Some "b.test")) (fun () -> certificate t (Some "b.test")) in
    Hunt_unit.check "both have it" (same_ one other);
    (* twice for an order: before the lease, and with it *)
    Hunt_unit.check_eq "looked after by one" ~expected:"2" ~got:(string_of_int !looks);
    sleep (61. *. days);
    Hunt_unit.check_eq "and by one from then on" ~expected:"4" ~got:(string_of_int !looks)
  in
  let slowly = ref (fun _ -> ()) in
  let on_demand _ = incr asked; !slowly (if !asked = 1 then 1. else 10.); true in
  ignore (lives_ ~store:counted ~names:[] ~on_demand ~for_:0. ~authority:(gives_ ()) (fun t ~sleep -> slowly := sleep; comes t ~sleep))

let%test_unit "a store that keeps nothing is told of, and the certificate is served all the same" =
  let broken = { (Cert_store.memory ()) with put = (fun _ _ -> raise (Sys_error "/certificates: No space left on device")) } in
  let _, log = lives_ ~store:broken ~for_:1. ~authority:(gives_ ()) (fun t ~sleep:_ -> Hunt_unit.check "served" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "told" (List.exists (fun line -> String.ends_with ~suffix:"/certificates: No space left on device" line) log)

let%test_unit "a store that is away when the server starts keeps it from nothing, however it says so" =
  let away = ref true and store = Cert_store.memory () in
  store.put "a.test.pem" (given_ ~now:0. "a.test");
  let get key = if !away then failwith "the database does not answer" else store.get key in
  let orders, log =
    lives_ ~store:{ store with get } ~for_:0. ~authority:(refuses_ ()) (fun t ~sleep ->
        Hunt_unit.check "none yet" (certificate t (Some "a.test") = None);
        away := false;
        sleep 31.;
        Hunt_unit.check "and then the one it has" (certificate t (Some "a.test") <> None))
  in
  Hunt_unit.check "no order" (orders = []);
  Hunt_unit.check "told" (List.mem "no certificate for a.test yet, the next try is in 30 s: the database does not answer" log)

let%test_unit "a certificate that the store did not take is put there as soon as it takes one, and not ordered again" =
  let store = Cert_store.memory () and full = ref true and tries = ref 0 in
  let put key text =
    if String.ends_with ~suffix:".pem" key then (incr tries; if !full then raise (Sys_error "/certificates: No space left on device"));
    store.put key text
  in
  let orders, log =
    lives_ ~store:{ store with put } ~for_:hour ~authority:(gives_ ()) (fun t ~sleep ->
        sleep 40.;
        Hunt_unit.check "served all the while" (certificate t (Some "a.test") <> None);
        Hunt_unit.check_eq "tried at once and after half a minute" ~expected:"2" ~got:(string_of_int !tries);
        full := false)
  in
  Hunt_unit.check "one order" (times orders = [ 0. ]);
  Hunt_unit.check_eq "and once more, a minute later" ~expected:"3" ~got:(string_of_int !tries);
  Hunt_unit.check "the log says what is wrong, and with which"
    (List.mem "the certificate for a.test until 1970-04-01 could not be kept, so that a server which starts anew has to order another. The next try is in 30 s: /certificates: No space left on device" log);
  let orders, _ = lives_ ~store ~for_:1. ~authority:(refuses_ ()) (fun t ~sleep:_ -> Hunt_unit.check "there for the next server" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "which orders none" (orders = [])

let%test_unit "whoever has a newer one than the store gives it, and an older one never takes its place" =
  let store = Cert_store.memory () and newer = given_ ~now:(10. *. days) "a.test" and older = given_ ~now:0. "a.test" in
  store.put "a.test.pem" newer;
  let looks t ~sleep =
    store.put "a.test.pem" older;
    sleep (71. *. days);
    Hunt_unit.check "what is served" (certificate t (Some "a.test") <> None)
  in
  let orders, _ = lives_ ~store ~for_:0. ~authority:(gives_ ()) looks in
  Hunt_unit.check "it goes by the newer one" (times orders = [ 70. *. days ])

let%test "nothing breaks with what is no certificate, or one for another key" =
  let one = given_ ~now:0. "a.test" and other = given_ ~now:0. "a.test" in
  let cut text = String.sub text 0 (String.length text / 2) in
  let key_of pem = List.hd (String.split_on_char 'C' pem) in
  List.for_all (fun pem -> read pem = None) [ ""; "nonsense"; cut one; key_of one; X509.Private_key.encode_pem (X509.Private_key.generate `P256) ^ other ] && read one <> None
