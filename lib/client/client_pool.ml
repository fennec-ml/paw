(* Connections that wait for the next request to the same server. *)

type whom = { secure : bool; host : string; port : int; public : bool; authenticator : X509.Authenticator.t option }
type line = { server : Dial.t; input : Eio.Buf_read.t; hang_up : unit -> unit }
type idle = { whom : whom; line : line; since : float }

type t = { sw : Eio.Switch.t; domain : Domain.id; mutable idle : idle list (* the last one first *); mutable is_swept : bool }

(* Many servers close one after a minute, and some after five seconds, which is seen when it is taken. *)
let longest = 30.
let most = 64

let here : t Eio.Fiber.key = Eio.Fiber.create_key ()

(* its fibers and their connections belong to one domain *)
let current () = match Eio.Fiber.get here with Some t when t.domain = Domain.self () -> Some t | _ -> None

let run f =
  match current () with
  | Some _ -> f ()
  | None -> Eio.Switch.run ~name:"kept connections" @@ fun sw -> Eio.Fiber.with_binding here { sw; domain = Domain.self (); idle = []; is_swept = false } f

let is_same a b =
  a.secure = b.secure && a.port = b.port && a.public = b.public && a.host = b.host
  && match (a.authenticator, b.authenticator) with None, None -> true | Some a, Some b -> a == b | _ -> false

let now = Unix.gettimeofday

let drop t is_one =
  let out, idle = List.partition is_one t.idle in
  t.idle <- idle;
  List.iter (fun idle -> idle.line.hang_up ()) out

let rec take t whom =
  match List.find_opt (fun idle -> is_same idle.whom whom) t.idle with
  | None -> None
  | Some found ->
    t.idle <- List.filter (fun idle -> idle != found) t.idle;
    if now () -. found.since < longest && Dial.is_quiet found.line.server then Some found.line else begin found.line.hang_up (); take t whom end

(* It is there as long as there is something to sweep. *)
let rec sweep t () =
  Eio_unix.sleep (longest /. 2.);
  drop t (fun idle -> now () -. idle.since >= longest);
  if t.idle = [] then begin t.is_swept <- false; `Stop_daemon end else sweep t ()

let keep t whom line =
  t.idle <- { whom; line; since = now () } :: t.idle;
  if List.compare_length_with t.idle most > 0 then begin
    let oldest = List.nth t.idle most in
    drop t (fun idle -> idle == oldest)
  end;
  if not t.is_swept then begin t.is_swept <- true; Eio.Fiber.fork_daemon ~sw:t.sw (sweep t) end

(* The connection has a fiber and a switch of its own, so that all it holds is gone when it is hung up, whoever has asked for it. *)
let dial t whom ~net ?patience () =
  let answered, answer = Eio.Promise.create () and over, hang_up = Eio.Promise.create () in
  let hang_up () = ignore (Eio.Promise.try_resolve hang_up ()) in
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      (try
         Eio.Switch.run ~name:"a kept connection" @@ fun sw ->
         let call () = Dial.on ~sw ~net ?patience ~public:whom.public ~host:whom.host ~port:whom.port () in
         match Eio.Fiber.first (fun () -> Some (call ())) (fun () -> Eio.Promise.await over; None) with
         | Some server -> Eio.Promise.resolve_ok answer server; Eio.Promise.await over
         | None -> ()
       with
       | Eio.Cancel.Cancelled _ as e -> ignore (Eio.Promise.try_resolve answer (Error e)); raise e
       | e -> ignore (Eio.Promise.try_resolve answer (Error e)));
      `Stop_daemon);
  match Eio.Promise.await_exn answered with server -> (server, hang_up) | exception e -> hang_up (); raise e
