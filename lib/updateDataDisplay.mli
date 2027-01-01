val print_mod : Config.config -> Geneweb_db.Driver.base -> unit
(** Displays a menu for updating Geneweb's dictionary of names, last names,
    locations, sources and professions. *)

val print_list :
  Geneweb_http.Connection.t -> Config.config -> Geneweb_db.Driver.base -> unit
(** [print_list conn conf base] prints the list of persons (m=L): those of the
    entry [key] of the book [data], those of a level [lv] of m=PLACES, or those
    given by [i0]... [nb] (with their places [p0]... or [k]). The rows are
    prepared here, sorted by surname, first name and occurrence, and sent as
    JSON to the script of list.txt, which sorts them by date and shows or hides
    their dates and parents without reloading. When a single person is linked to
    [key] or [lv], it redirects instead to their edit form for a wizard (to its
    titles for the books of titles and estates), to their page otherwise. *)

val print_mod_ok : Config.config -> Geneweb_db.Driver.base -> unit
(** Updates persons linked to the updated data. With [ajax], answers in JSON
    instead of a page. When more than [book_bulk_confirm] records (150 by
    default) use the entry, or when semi-public persons lose their consent
    ({!Update.loses_consent}), and the request has no [confirm=on], nothing is
    updated: [success] is [false], [confirm] gives the number of records,
    [message] asks to validate again and [persons] lists these semi-public
    persons ([name] and [url]). Otherwise [success], and on success the
    notification [label], the old and new values [before] and [after], the id
    [key] of the new value, its number of records [records], [entry] (the new
    value as its book lists it), [place] (its place in the book page [s]: the
    group [ini], the key [prev] of the entry before it and the heading [head],
    [null] when it is not on that page) and [url] (the book page of the new
    value); on failure a [message]. *)
