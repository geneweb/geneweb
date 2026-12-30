val print :
  Config.config -> Geneweb_db.Driver.base -> Geneweb_db.Driver.person -> unit
(** [print conf base p] displays the family time line of [p] ([m=LIFELINES]):
    the template [lifelines], then the lives of the relatives of [p] in JSON,
    drawn by [lifelines.js]. The relatives are those of
    {!CousinsDisplay.relatives} up to the degree of kinship [v] (3 by default),
    the children adopted by them, the parents of the spouses of [p] and its
    adoptive parents, but the unknown persons "? ?". They are sorted by birth
    ({!Lifelines.birth}), their spans of life computed by {!Lifelines.life}. The
    dates, the events and the occupation of a person are only given to those who
    may see them ({!Util.authorized_age}). *)
