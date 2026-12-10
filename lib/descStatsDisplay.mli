val compute_json :
  Config.config ->
  Geneweb_db.Driver.base ->
  int ->
  Geneweb_db.Driver.person ->
  string
(** [compute_json conf base limit p] walks the descendants of [p] once, up to
    the generation [limit], each one at the first generation where it is met,
    and returns for the menu of the descendants
    [{"max":m,"limit":limit,"more":b,"data":[…]}]: [m] the last generation met,
    [b] whether descendants follow the generation [limit], and for each
    generation [v] its label [t], its number of descendants [n_l], their total
    from the children [n] and the years of their lives [per]. *)
