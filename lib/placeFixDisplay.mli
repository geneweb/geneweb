val print : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=PLACE_TERMS&fix=<rule>]: the bulk corrections of places, one rule of
    {!PlaceFix} at a time, the rules listed and numbered first.
    - no [go=on]: the filters of the rule only, nothing computed;
    - [go=on]: the places rewritten by the rule, a page of them ([pg], [n]),
      filtered by a word ([fw]), a town ([fv], rule [commune]), with a spelling
      tolerance ([fd]); for the rule [term], the term to correct ([et]), its
      replacement ([eb]) and [ep=on] to write ", xxx" as " (xxx)". The lines
      come unchecked, with the form leading to [m=PLACE_TERMS_OK]. Reserved to
      the wizards of [bulk_corrections] in the .gwf, if it is set. *)

val print_ok : Config.config -> Geneweb_db.Driver.base -> unit
(** [m=PLACE_TERMS_OK&fix=<rule>]: applies the places checked on the preview
    (see {!PlaceRename.apply}) and commits. *)
