open Config

val print :
  config ->
  Geneweb_db.Driver.base ->
  Geneweb_db.Driver.person ->
  Geneweb_db.Driver.person option ->
  unit
(** [print conf base p p1] entry point for the [m=R] route. Renders the
    relationship between [p1] and [p] when [p1] is provided; otherwise falls
    back to the [relmenu] template. Honours the [et=S] (shortest path), [et=M]
    (by-marriage) and [long=on] URL parameters. Reports a base loop via
    {!Hutil.rheader} when [Consang.TopologicalSortError] is raised during
    computation. *)

val print_multi :
  Geneweb_http.Connection.t -> config -> Geneweb_db.Driver.base -> unit
(** [print_multi conf base] entry point for the [m=RLM] route. Collects persons
    from the [i1], [i2], ... URL parameters and renders the multi-person
    relationship DAG: the shortest paths from each one to the next, or, with
    [only=on], the listed persons and no other one. Performs an HTTP redirect to
    a canonical URL when person-pool parameters (PNOC) are detected. *)

val kinship_label : config -> Def.sex -> half:bool -> int -> int -> string
(** [kinship_label conf sex ~half x1 x2] names, agreeing with [sex], the
    relative found [x1] generations up then [x2] generations down: "the father",
    "an uncle", "a cousin"... With [half], a single common ancestor. *)

val parent_in_law_label : config -> Def.sex -> Def.sex -> Adef.safe_string
(** [parent_in_law_label conf child_sex sex] is "the father-in-law" or "the
    mother-in-law" of a person of sex [child_sex]. *)

val child_in_law_label : config -> Def.sex -> Def.sex -> Adef.safe_string
(** [child_in_law_label conf sex parent_sex] is "a son-in-law" or "a
    daughter-in-law" of a person of sex [parent_sex]. *)

val brother_in_law_label : config -> Def.sex -> Def.sex -> Adef.safe_string
(** [brother_in_law_label conf sex self_sex] is "a brother-in-law" or "a
    sister-in-law" of a person of sex [self_sex]. *)
