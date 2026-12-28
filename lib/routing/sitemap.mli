(** A sitemap, [/sitemap.xml], from which a search engine learns of all pages ({{:https://www.sitemaps.org/protocol.html} sitemaps.org}).

    {[
      let pages () = Sitemap.page "/" :: List.map (fun id -> Sitemap.page ~changefreq:"daily" ("/jobs/" ^ string_of_int id)) ids
      let app = Paw.endpoint () |> Paw.get "/sitemap.xml" (Sitemap.serve pages)
    ]}

    [robots.txt] says where it is: [Sitemap: https://example.com/sitemap.xml]. *)

type entry = { loc : string; modified : float option; changefreq : string option; priority : float option; languages : (string * string) list }

(** A page, by its path or a whole address.
    @param modified when it was changed, in seconds since 1970
    @param changefreq ["hourly"], ["daily"], ["weekly"] and so on
    @param priority from 0 to 1, among the pages of this site
    @param languages this page in each of its languages, itself as well: [[ ("en", "/en/fox"); ("de", "/de/fuchs"); ("x-default", "/en/fox") ]], where the last
      is for everybody else *)
val page : ?modified:float -> ?changefreq:string -> ?priority:float -> ?languages:(string * string) list -> string -> entry

(** Asks for the pages each time.
    @param endpoint whose address stands before a path, as in {!Url.absolute} *)
val serve : ?endpoint:string -> (unit -> entry list) -> Conn.t -> Conn.t

(** The document alone. *)
val render : ?endpoint:string -> entry list -> string

(** So many pages fit into one, 50,000. All others are left out. *)
val max_urls : int
