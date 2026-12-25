(* Where the account with an authority and its certificates are kept. Which place is right depends on where the app runs, so it is a
   record of functions that an app can make for itself. *)

type t = {
  get : string -> string option;
  put : string -> string -> unit;
  delete : string -> unit;
  with_lease : string -> (unit -> unit) -> bool;
}

(* one at a time for each key, within this process *)
let one_at_a_time () =
  let held = Hashtbl.create 8 and lock = Mutex.create () in
  fun key f ->
    let mine = Mutex.protect lock (fun () -> (not (Hashtbl.mem held key)) && (Hashtbl.add held key (); true)) in
    mine && Fun.protect ~finally:(fun () -> Mutex.protect lock (fun () -> Hashtbl.remove held key)) f

let memory () =
  let kept = Hashtbl.create 16 and lock = Mutex.create () and alone = one_at_a_time () in
  {
    get = (fun key -> Mutex.protect lock (fun () -> Hashtbl.find_opt kept key));
    put = (fun key text -> Mutex.protect lock (fun () -> Hashtbl.replace kept key text));
    delete = (fun key -> Mutex.protect lock (fun () -> Hashtbl.remove kept key));
    with_lease = (fun key f -> alone key (fun () -> f (); true));
  }

let rec make_folder path =
  if not (Sys.file_exists path) then begin
    make_folder (Filename.dirname path);
    try Unix.mkdir path 0o700 with Unix.Unix_error (EEXIST, _, _) -> ()
  end

(* The system's locks on files hold only other processes off. *)
let alone_here = one_at_a_time ()

let file ~dir =
  let path key = Filename.concat dir (String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-') as c -> c | _ -> '_') key) in
  let get key =
    match In_channel.with_open_bin (path key) In_channel.input_all with
    | text -> Some text
    | exception Sys_error _ when not (Sys.file_exists (path key)) -> None
  in
  (* for nobody else to read from the first moment on, and there as a whole or not at all, also when the power fails *)
  let put key text =
    make_folder dir;
    let made, out = Filename.open_temp_file ~mode:[ Open_binary ] ~perms:0o600 ~temp_dir:dir "new-" ".tmp" in
    try
      output_string out text;
      flush out;
      Unix.fsync (Unix.descr_of_out_channel out);
      close_out out;
      Sys.rename made (path key)
    with e -> close_out_noerr out; (try Sys.remove made with Sys_error _ -> ()); raise e
  in
  let delete key = try Sys.remove (path key) with Sys_error _ when not (Sys.file_exists (path key)) -> () in
  (* A lock and not the mere existence of the file, which stays: the system takes the lock away when its process ends, in whatever way. *)
  let with_lease key f =
    let path = path (key ^ ".lock") in
    alone_here path @@ fun () ->
    make_folder dir;
    let file = Unix.openfile path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
    Fun.protect ~finally:(fun () -> Unix.close file) @@ fun () ->
    match Unix.lockf file F_TLOCK 0 with
    | () -> f (); true
    | exception Unix.Unix_error ((EAGAIN | EACCES), _, _) -> false
    | exception Unix.Unix_error (code, _, _) -> raise (Sys_error (Printf.sprintf "%s cannot be locked (%s), so nobody could tell whether another process orders, too" path (Unix.error_message code)))
  in
  { get; put; delete; with_lease }
