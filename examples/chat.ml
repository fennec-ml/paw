(* A websocket for everybody who has the page open: what one says, all hear. *)

let page =
  {|<!doctype html><meta charset="utf-8"><title>Chat</title>
<ul id="said"></ul><form><input autofocus><button>Say</button></form>
<script>
  const socket = new WebSocket(location.href.replace('http', 'ws') + 'chat')
  const field = document.querySelector('input')
  socket.onmessage = heard => said.append(Object.assign(document.createElement('li'), { textContent: heard.data }))
  document.querySelector('form').onsubmit = sent => { sent.preventDefault(); socket.send(field.value); field.value = '' }
</script>|}

(* They come and go on all cores. To send never waits, so one who reads slowly holds up nobody. *)
let there : Paw.Ws_channel.t list Atomic.t = Atomic.make []

let rec change f =
  let before = Atomic.get there in
  if not (Atomic.compare_and_set there before (f before)) then change f

let join (channel : Paw.Ws_channel.t) =
  change (List.cons channel);
  channel.on_close <- (fun () -> change (List.filter (( != ) channel)));
  channel.on_text <- (fun text -> List.iter (fun (each : Paw.Ws_channel.t) -> each.send text) (Atomic.get there))

let app = Paw.endpoint () |> Paw.get "/" (Paw.html page) |> Paw.use (Paw.Websocket.make "/chat" join)
let () = Paw.serve [ app ]
