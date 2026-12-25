(* Files of any size, of which never more than a few kilobytes are in memory: they go to the disk while they come in.

     curl -F file=@holiday.mov localhost:4000/ *)

let page = {|<!doctype html><title>Upload</title><form method="post" enctype="multipart/form-data"><input type="file" name="file" multiple><button>Send</button></form>|}
let gigabytes n = n * 1024 * 1024 * 1024

(* A name that somebody else has chosen is no name for a file here, but it can be shown. *)
let store c =
  let lines = ref [] in
  Paw.Conn.each_part c (fun (part : Paw.Multipart.incoming) ->
      match part.filename with
      | None -> ()
      | Some name ->
        let path = Filename.temp_file "upload-" "" in
        Eio.Path.with_open_out ~create:`Never Eio.Path.((Paw.env ())#fs / path) (fun file -> Eio.Flow.copy part.body file);
        lines := Printf.sprintf "%s is in %s now, with %d bytes" name path (Unix.stat path).st_size :: !lines);
  Paw.text (String.concat "\n" (List.rev !lines)) c

let app = Paw.endpoint () |> Paw.get "/" (Paw.html page) |> Paw.post "/" ~body:(`Stream (gigabytes 4)) store
let () = Paw.serve [ app ]
