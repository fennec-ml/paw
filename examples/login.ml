(* Who has signed in, and what only they may see. The session is in a signed cookie, and the key for that is made from PAW_SECRET, which
   production asks for. *)

let escape = Paw.Http.escape_html
let user c = Paw.Session.get c "user"

(* a page of somebody else could send this form, too, but it does not know the token *)
let form action button c inputs =
  Printf.sprintf {|<form method="post" action="%s"><input type="hidden" name="_csrf_token" value="%s">%s<button>%s</button></form>|} action (Paw.Csrf.token c)
    inputs button

let home c =
  match user c with
  | None -> Paw.html (form "/login" "Sign in" c {|<input name="name" placeholder="Your name" required>|}) c
  | Some name -> Paw.html (Printf.sprintf {|<p>Hello %s. <a href="/account">Your account</a></p>%s|} (escape name) (form "/logout" "Sign out" c "")) c

(* a real one looks at a password here *)
let login c =
  match Paw.body_param c "name" with
  | None | Some "" -> Paw.redirect "/" c
  | Some name -> Paw.redirect "/account" (Paw.Session.set (Paw.Session.renew c) "user" name)

let logout c = Paw.redirect "/" (Paw.Session.clear c)
let only_users c = if user c = None then Paw.redirect "/" c else c

let app =
  Paw.endpoint ()
  |> Paw.use (Paw.Logger.make ())
  |> Paw.use (Paw.Session.make ())
  |> Paw.use (Paw.Csrf.make ())
  |> Paw.use_matched (Paw.under [ "/account" ] only_users)
  |> Paw.use_matched (Paw.under [ "/login" ] (Paw.Rate_limit.make ~capacity:10 ~per_second:0.1 ()))
  |> Paw.get "/" home
  |> Paw.post "/login" login
  |> Paw.post "/logout" logout
  |> Paw.get "/account" (fun c -> Paw.html (Printf.sprintf "<p>Only %s sees this.</p>" (escape (Option.get (user c)))) c)

let () = Paw.serve [ app ]
