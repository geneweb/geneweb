val compute_json :
  Config.config ->
  Geneweb_db.Driver.base ->
  int ->
  Geneweb_db.Driver.person ->
  string
(** [compute_json conf base limit p] walks all the descendants of [p] once, each
    one at the first generation where it is met, and returns for the menu of the
    descendants [{"max":m,"limit":limit,"data":[…]}]: [m] the last generation,
    [limit] the generations the tools show at most, and for each generation [v]
    its label [t], its number of descendants [n_l], their total from the
    children [n] and the years of their lives [per]. *)
