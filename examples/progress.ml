(* Events for a page, for as long as it is open. A websocket is only needed where the page has something to say, too. *)

let page =
  {|<!doctype html><meta charset="utf-8"><title>Progress</title>
<progress max="20" value="0"></progress>
<script>
  const events = new EventSource('/events')
  events.addEventListener('step', step => document.querySelector('progress').value = step.data)
  events.addEventListener('done', () => events.close())
</script>|}

(* If the page is closed, push raises, and that is the end of it. *)
let work ~push =
  for step = 1 to 20 do
    Eio_unix.sleep 0.2;
    push ?event:(Some "step") ?id:None ?retry:None (string_of_int step)
  done;
  push ?event:(Some "done") ?id:None ?retry:None ""

let app = Paw.endpoint () |> Paw.get "/" (Paw.html page) |> Paw.get "/events" (Paw.sse work)
let () = Paw.serve [ app ]
