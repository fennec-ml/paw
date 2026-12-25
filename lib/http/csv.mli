(** Reads and writes CSV, tables as spreadsheets have them (RFC 4180).

    {[
      let export = Csv.to_string ~bom:true ~neutralize:true [ [ "name"; "region" ]; [ "Ridge"; "north" ] ]

      let emails upload =
        match Csv.records upload with
        | Ok rows -> List.map (fun row -> Csv.get row "email") rows
        | Error e -> failwith (Printf.sprintf "line %d: %s" e.line e.msg)
    ]}

    Lines may end in any way, a cell in quotes may have line breaks in it, and the mark that Excel puts before a file is passed over. *)

(** On which line it is, counted from 1, and what is wrong. The only thing that can be is a quote without its end, or no header. *)
type error = { line : int; msg : string }

(** A row by the names of its columns. *)
type record = { line : int; cells : (string * string) list }

(** The rows below the first one, which has the names. A row may have fewer cells than there are names, and what it has more is left out. Empty lines
    are there, so that somebody can be told of them: {!is_blank}.
    @param sep a semicolon in many countries of Europe, [','] without it
    @param neutralized it was written with [~neutralize:true], and each cell is to be as it was before: {!restore} *)
val records : ?sep:char -> ?neutralized:bool -> string -> (record list, error) result

(** What stands in this column, or [""]. *)
val get : record -> string -> string

(** Nothing stands in it. *)
val is_blank : record -> bool

(** All rows as they are. *)
val parse : ?sep:char -> ?neutralized:bool -> string -> (string list list, error) result

(** @param bom begins with the mark without which Excel gets letters such as ü wrong
    @param neutralize for a table with texts of visitors that somebody opens in a spreadsheet: a cell that would be run there as a formula, such as
    [=HYPERLINK(…)], gets an apostrophe in front and is shown. A number stays one, also [-5]. *)
val to_string : ?sep:char -> ?bom:bool -> ?neutralize:bool -> string list list -> string

(** Takes the apostrophe of [~neutralize] away again, and leaves any other cell as it is. *)
val restore : string -> string

(** ["text/csv; charset=utf-8"] *)
val content_type : string
