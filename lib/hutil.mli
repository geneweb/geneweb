(* Copyright (c) 2007 INRIA *)

open Config

val header_without_http_nor_home :
  ?query:Adef.encoded_string -> config -> (bool -> unit) -> unit
(** [header_without_http_nor_home ?query conf title] prints the page <head> and
    opens <body>. [query] is the query of the permalink, by default the current
    query without key conversion (see {!Permalink.query_aux}). *)

val include_home_template : config -> unit
(** [include_home_template conf] prints [home.txt]: the floating home, search
    and random person buttons. *)

val header_with_title :
  ?error:bool ->
  ?fluid:bool ->
  ?h1_class:string ->
  ?query:Adef.encoded_string ->
  config ->
  (bool -> unit) ->
  unit
(** Prints HTTP header, HTML page header with <!DOCTYPE>, <head>, <body>, home
    template, container <div>, and <h1> title.
    @param error red title if [true]
    @param fluid container-fluid if [true]
    @param h1_class extra classes on the <h1> (e.g. ["h2"] for long titles)
    @param query permalink query, see {!header_without_http_nor_home} *)

val header_without_title :
  ?title:(bool -> unit) -> ?query:Adef.encoded_string -> config -> unit
(** Similar to [header] but without any <h1> title element. [title true] prints
    the content of the <title> element, empty by default.
    @param query permalink query, see {!header_without_http_nor_home} *)

val header :
  ?error:bool ->
  ?fluid:bool ->
  ?h1_class:string ->
  ?query:Adef.encoded_string ->
  config ->
  (bool -> unit) ->
  unit
(** Main header. [title true] prints in <title>, [title false] prints in <h1>.
*)

val rheader : config -> (bool -> unit) -> unit
(** Same as [header ~error:true]. *)

val trailer : config -> unit
(** Prints trl, copyr, closes container, js, timing, </body>. *)

val incorrect_request : ?comment:string -> config -> unit
(** Sends HTTP 400 Bad Request. *)
