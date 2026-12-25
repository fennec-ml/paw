(* Takes the examples out of the documentation, for the compiler to read.

   extract.exe PATH …          all of them as one file
   extract.exe --first PATH    the first one of them alone *)

let read path = In_channel.with_open_bin path In_channel.input_all

let find part text from =
  let n = String.length part in
  let rec go i = if i + n > String.length text then None else if String.sub text i n = part then Some i else go (i + 1) in
  go from

(* where each begins, and what it is *)
let between opening closing path =
  let text = read path in
  let line at = 1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub text 0 at) in
  let rec go from =
    match find opening text from with
    | None -> []
    | Some at ->
      let first = at + String.length opening in
      let last = Option.get (find closing text first) in
      (line first, String.sub text first (last - first)) :: go (last + String.length closing)
  in
  go 0

let of_ocaml path = if Filename.check_suffix path ".md" then between "```ocaml\n" "```" path else between "{[" "]}" path

(* A mistake is told with the place where it is. Nothing of it is run. *)
let print path (line, example) = Printf.printf "let _ = fun () -> let module _ = struct open Names;;\n# %d %S\n%s\nend in ()\n\n" line path example

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [ "--first"; path ] -> print_string (snd (List.hd (of_ocaml path)))
  | paths -> List.iter (fun path -> List.iter (print path) (of_ocaml path)) paths
