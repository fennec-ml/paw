(* An API of JSON, which tells of itself at /. Paw has no opinion about JSON: a real one would take a library for it.

     curl -d title=Water localhost:4000/tasks
     curl -X DELETE localhost:4000/tasks/1 *)

(* requests are answered on all cores, so what they share needs a lock *)
let tasks : (int, string) Hashtbl.t = Hashtbl.create 16
let lock = Mutex.create ()
let last = Atomic.make 0

let of_task (id, title) = Printf.sprintf {|{"id":%d,"title":"%s"}|} id (Paw.Http.escape_json title)
let nobody = Paw.json ~status:404 {|{"error":"no such task"}|}

let all c =
  let found = Mutex.protect lock (fun () -> List.sort compare (List.of_seq (Hashtbl.to_seq tasks))) in
  Paw.json ("[" ^ String.concat "," (List.map of_task found) ^ "]") c

let add c =
  match Paw.body_param c "title" with
  | None | Some "" -> Paw.json ~status:422 {|{"error":"a task needs a title"}|} c
  | Some title ->
    let id = 1 + Atomic.fetch_and_add last 1 in
    Mutex.protect lock (fun () -> Hashtbl.replace tasks id title);
    c |> Paw.set_header "Location" (Printf.sprintf "/tasks/%d" id) |> Paw.json ~status:201 (of_task (id, title))

(* the task that the path names, and what [use] makes of it, while nobody else changes it *)
let with_task use c =
  match int_of_string_opt (Paw.segment c "id") with
  | None -> nobody c
  | Some id -> Mutex.protect lock (fun () -> match Hashtbl.find_opt tasks id with None -> nobody c | Some title -> use id title c)

let show id title = Paw.json (of_task (id, title))
let remove id _ c = Hashtbl.remove tasks id; Paw.send ~status:204 ~content_type:"application/json" "" c

let about routes =
  let line (r : Paw.Endpoint.route_info) = Printf.sprintf "%-6s %-12s %s" (Paw.Http.string_of_meth r.meth) r.path r.doc in
  Paw.text (String.concat "\n" (List.map line routes))

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.use (Paw.Request_id.make ())
  |> Paw.get "/tasks" ~doc:"all of them" all
  |> Paw.post "/tasks" ~doc:"a new one, with a title" add
  |> Paw.get "/tasks/:id" ~doc:"one" (with_task show)
  |> Paw.delete "/tasks/:id" ~doc:"away with it" (with_task remove)
  |> Paw.describe "/" about

let () = Paw.serve ~on_error:Paw.json_errors [ app ]
