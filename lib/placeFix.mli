(** Bulk corrections of the places dictionary: places whose whole string is
    rewritten by a fixed rule, previewed and applied like the other renamings of
    places ({!PlaceRename}). *)

type rule =
  | Dept_suffix
      (** ["(info) terms, Département"] becomes
          ["[info] - terms (Département)"]: a leading parenthesised part is made
          the suburb, and a final French department is put in parentheses (see
          {!dept_suffix}). *)
  | Dept_info_last
      (** ["terms, Département, info"] becomes ["[info] - terms (Département)"]:
          a last term after the department, possibly in parentheses
          (["terms, Département (info)"]), is made the suburb (see
          {!dept_info_last}). *)
  | Dept_number
      (** a department given by its number: ["terms, 50, Manche"] or
          ["terms, Manche (50)"] becomes ["terms (Manche)"], and ["terms (50)"]
          becomes ["terms (Manche)"] when that place exists (see
          {!dept_number}). *)
  | Address
      (** a street address or a parish first: ["12 rue X, terms (Manche)"]
          becomes ["[12, rue X] - terms (Manche)"],
          ["paroisse X, terms, Manche"] becomes
          ["[paroisse X] - terms (Manche)"] (see {!address}). *)
  | Saint
      (** ["St"] and ["Ste"] followed by a space or a dash become ["Saint-"] and
          ["Sainte-"], except ["St "] in English-speaking countries (see
          {!saint}). *)
  | Words
      (** in the suburb (["[...]"]), common words such as église, moulin,
          château, rue written in their right spelling and case:
          ["[Eglise Saint-Pierre] - Caen"] becomes
          ["[église Saint-Pierre] - Caen"] (see {!words}). *)
  | Commune
      (** a place ending with a town of France without its department:
          ["xxx, ville"] becomes ["xxx, ville (département)"] and
          ["xxx (ville)"] ["xxx, ville (département)"] when the town is the name
          of communes of one department only; the districts of Paris, Lyon and
          Marseille: ["Paris XVI"] becomes ["Paris 16e"] (see {!commune_dept}).
      *)
  | Term
      (** a term chosen by the wizard replaced by another one in every place
          containing it (see {!edit_term}). *)

val rules : rule list
(** All the rules, in the order of their pages. *)

val rule_of_string : string -> rule option
(** The rule of the form field [fix]: ["dept"] is {!Dept_suffix}, ["dept-info"]
    {!Dept_info_last}, ["dept-num"] {!Dept_number}, ["addr"] {!Address},
    ["saint"] {!Saint}, ["words"] {!Words}, ["commune"] {!Commune}, ["term"]
    {!Term}. *)

val string_of_rule : rule -> string

val departement : string -> string option
(** [departement t] is the official spelling of the French department [t], or
    [None] when [t] is no department. Case, accents, hyphens, spaces and
    "Saint"/"St" are ignored ({!PlaceTerms.cluster_key}). The departments of
    today (Paris excepted: it is mostly a town in the places) and the former
    ones (Seine-et-Oise, Basses-Pyrénées, Côtes-du-Nord...) are known. *)

val dept_suffix : ?communes:FrCommunes.t -> string -> string option
(** [dept_suffix s] rewrites [s] when it is ["(info) sep t1, ..., tn, D"]:
    - [info] not empty, without brackets nor parentheses;
    - [sep] one or several spaces, or a comma or a dash (-, – or —) with
      optional spaces around;
    - [t1, ..., tn] at least one term, without brackets nor parentheses;
    - [D] a French department ({!departement}), possibly written ["tn (D)"]
      instead of ["tn, D"].

    The result is ["[info] - t1, ..., tn (D)"], [D] in its official spelling, or
    ["info, t1, ..., tn (D)"] when [info] is the name of a commune of [D] in
    [communes] (["(Saint-Pair-sur-Mer) Granville, Manche"] becomes
    ["Saint-Pair-sur-Mer, Granville (Manche)"]; "Le Bourg", a commune of the
    Lot, stays a suburb in the Manche). The words of the suburb are written as
    by {!words}, but for its terms that are the names of communes of France in
    [communes]: ["(Eglise Saint-Pierre) Caen, Calvados"] becomes
    ["[église Saint-Pierre] - Caen (Calvados)"]. [None] when [s] has not this
    form, or is already written so. *)

val dept_info_last : ?communes:FrCommunes.t -> string -> string option
(** [dept_info_last s] rewrites [s] when it is ["t1, ..., tn, D, info"] or
    ["t1, ..., tn, D (info)"]:
    - [t1, ..., tn] at least one term, without brackets nor parentheses;
    - [D] a French department ({!departement}), possibly written ["tn (D)"]
      instead of ["tn, D"];
    - [info] not empty, without brackets nor parentheses, and neither a
      department nor a level above one: France, a region, an old province, an
      overseas term (outre-mer, DOM-TOM, Antilles, collectivities...)
      ("Saint-Pair, Manche, France" or "Saint-Pair, Manche, Normandie" are left
      as they are).

    The result is ["[info] - t1, ..., tn (D)"], [D] in its official spelling,
    the words of the suburb written as by {!dept_suffix}. [None] when [s] has
    not this form (a place with a suburb already, for instance). *)

val dept_number : exists:(string -> bool) -> string -> string option
(** [dept_number ~exists s] rewrites a place giving its department by its
    number, 1 to 95 (2A and 2B for Corsica; the former departments by the number
    they had: 78 is Yvelines or Seine-et-Oise), in two cases:
    - the number and the name are both its last terms, in either order and
      either form: ["t1, ..., tn, 50, Manche"], ["t1, ..., tn, Manche (50)"],
      ["t1, ..., tn (Manche), 50"], ["t1, ..., tn, Manche 50"]... becomes
      ["t1, ..., tn (Manche)"] when the number is the one of the name, the name
      kept as written (in its official spelling);
    - the number alone is its last term: ["t1, ..., tn (50)"] or
      ["t1, ..., tn, 50"] becomes the existing place ["t1, ..., tn (Manche)"]
      (or ["t1, ..., tn, Manche"]), [exists] telling whether a string is a place
      of the base.

    There must be at least one term before the department. A suburb
    (["[x] - ..."]) is kept. A number in a term with other text ("Paris 16",
    "Marseille 13", which may be districts) is not read as a department. *)

val address : ?communes:FrCommunes.t -> string -> string option
(** [address s] rewrites a place starting or ending with a street address or a
    church. The address is one or two terms:
    - a street: a word such as rue, avenue, boulevard, place, impasse, allée,
      chemin, quai, route... with or without a number ("12", "12-14", "12 bis",
      "12b", "n° 12") before or after it, the comma between them optional:
      ["12 rue X"], ["12, rue X"], ["rue X 12"], ["rue X, 12"], ["rue X"]; it is
      written ["12, rue X"] when it has a number;
    - a church: paroisse, église or chapelle, then a text.

    It comes first (["rue X, t1, ..., tn (D)"]) or last, after a comma or in
    parentheses (["t1, ..., tn (D), rue X"], ["t1, ..., tn, D (12 rue X)"]). The
    department [D] may be written ["tn, D"], ["tn (D)"] or ["tn, (D)"], and
    there must be at least one term before it. The result is
    ["[address] - t1, ..., tn (D)"], [D] in its official spelling. The words are
    compared ignoring case and accents. [None] when [s] has not this form. With
    [communes], the terms before the first commune of [D] go into the suburb
    with the address: ["12 rue X, Quartier du Port, Granville, Manche"] becomes
    ["[12, rue X, Quartier du Port] - Granville (Manche)"].

    Without street nor church, with [communes], whatever precedes the first term
    that is a commune of France goes into the suburb, when that commune is not
    ambiguous: with a department at the end, the first commune of that
    department (["Le Moulin, Hameau, Granville, Manche"] becomes
    ["[Le Moulin, Hameau] - Granville (Manche)"]); without department, a last
    term that is the name of communes of one department only, no term before it
    being a commune of that department (["Le Moulin, Granville"] becomes
    ["[Le Moulin] - Granville (Manche)"]). The terms put into the suburb tell no
    department, region nor country. The commune is then written as in [communes]
    (["Le Moulin, St Pair sur Mer"] becomes
    ["[Le Moulin] - Saint-Pair-sur-Mer (Manche)"]). *)

val saint : string -> string option
(** [saint s] replaces in [s] the words ["St"] and ["Ste"] followed by a space
    or a dash by ["Saint-"] and ["Sainte-"], keeping the case (["ST"] gives
    ["SAINT"], ["st"] gives ["saint"]): ["St Malo"] and ["St-Malo"] become
    ["Saint-Malo"], ["Fontaine-St-Martin"] ["Fontaine-Saint-Martin"]. When a
    term of [s] is an English-speaking country or one of its parts (England,
    United States, Ontario, Texas...; not Québec), ["St "] stands for "Street"
    and is kept: only ["St-"] is replaced. [None] when nothing is replaced. *)

val words : string -> string option
(** [words s] rewrites the suburb of [s], its bracketed part at the start, the
    common words of a suburb (allée, abbaye, château, chœur, église, école,
    hôpital, moulin, rue...) being written as in that list, in lower case with
    their accents: ["[Eglise Saint-Pierre] - Caen"] becomes
    ["[église Saint-Pierre] - Caen"], ["[Choeur de l'eglise] - Caen"]
    ["[chœur de l'église] - Caen"]. They are compared ignoring case and accents,
    as whole words: a word joined to another by a dash is part of a name and
    kept (["[Pont-Hébert] - ..."]). After an article (le, la, les, l', du, des,
    au, aux), a word with a capital is probably a name: its case is kept, its
    accents fixed (["[Le Moulin]"] is kept, ["[Le Chateau]"] becomes
    ["[Le Château]"]). The rest of the place is not changed. [None] when nothing
    is changed. *)

val load_communes : unit -> FrCommunes.t option
(** The communes of France of [etc/data/communes-fr.tsv] (Code officiel
    géographique de l'INSEE), found in the assets; [None] when the file is
    missing or cannot be read. *)

val commune_dept : FrCommunes.t -> string -> string option
(** [commune_dept r s] adds the department to a place of [s] ending with a town
    without department, when the town is unambiguous: the communes of [r] with
    its name (case and hyphens ignored, "St" read "Saint", but the accents
    counted: ["Berne"] is not ["Berné"], ["brehal"] not ["Bréhal"]), those of
    today or else the former ones (["Paramé"]), are all in one department.
    - ["ville"], ["xxx, ville"] become ["ville (D)"], ["xxx, ville (D)"];
    - ["xxx (ville)"] becomes ["xxx, ville (D)"];
    - a suburb ["[x] - "] is kept;
    - the town is written as in [r]: ["Corny sur Moselle"] becomes
      ["Corny-sur-Moselle (Moselle)"].

    A district of Paris, Lyon or Marseille is written as in [r] too, whatever
    follows it: ["Paris XVI"], ["Paris 16ème"], ["Paris (16e)"], ["Paris 75016"]
    and ["16e arr. de Paris"] become ["Paris 16e"], and ["Lyon 3ème"]
    ["Lyon 3e (Rhône)"]; ["Paris, 16"] is kept, as its number may be the one of
    a house.

    [None] when a term already tells the department, a region or the country
    (["Granville, Manche"], ["Granville (50)"], ["Granville, Normandie"],
    ["Granville, France"]), when the town is a department too ("Paris", and its
    districts: "Paris 16e"), or is unknown or ambiguous ("Montréal": Aude,
    Gers...). *)

val ends_abroad : string -> bool
(** [ends_abroad s]: the last term of [s], after its last comma or in its final
    parentheses, is a foreign country, current or former, in French or in
    English (["Mainz, Allemagne"], ["Gand (Belgique)"], ["Boston, USA"],
    ["Königsberg, Prusse"]). Such places are not proposed by {!plan}. *)

val filter_key : string -> string
(** [s] lowered for the filters: case, accents and punctuation ignored, the
    apostrophes (' ’ ‘ ʼ ʻ ´ ′), the dashes (- ‐ ‒ – — −) and the no-break
    spaces read as separators: ["l’Église"] and ["L'eglise"] give ["l eglise"],
    ["Saint—Pair"] and ["Saint-Pair"] ["saint pair"]. *)

val same_name : ?exact:bool -> ?dist:int -> string -> string -> bool
(** The same name, compared by {!PlaceTerms.cluster_key} once the apostrophes,
    dashes and no-break spaces of {!filter_key} are made ASCII. With [dist],
    they may differ by that many letters, as in {!has_word}. With [exact], the
    accents count, as in {!has_word}. *)

val within : int -> string -> string -> bool
(** [within d a b]: [a] and [b] are at a Levenshtein distance of [d] at most
    (letters inserted, removed or replaced). *)

val has_word : ?exact:bool -> ?dist:int -> string -> string -> bool
(** [has_word w s]: [s] contains the word, or the words, [w] as whole words,
    compared by {!filter_key}: ["pair"] is in ["Saint-Pair (Manche)"], not in
    ["Saint-Paire"]. With [dist] (default 0), [w] may differ by that many
    letters, after {!filter_key}: the distance allowed is 0 for a word of less
    than 4 letters, 1 at most below 8 letters. With [exact] (default [false]),
    the accents count, not the case, and [dist] is ignored: ["Berne"] is not in
    ["Berné (Morbihan)"]. *)

val town_of : string -> string
(** The town of a place written ["..., town (D)"] or ["[x] - town (D)"]: the
    last term before the department, as {!Commune} writes it. *)

type term_edit
(** A term to replace, and its replacement. *)

val term_edit : string -> by:string -> term_edit option
(** [term_edit text ~by]: [text] replaced by [by], both taken as they are,
    commas, parentheses and spaces included: ["Plouha, Côtes-d'Armor"] with
    [", Côtes-d'Armor"] replaced by [" (Côtes-du-Nord)"] becomes
    ["Plouha (Côtes-du-Nord)"]. [None] when [text] is only spaces. *)

val term_spans : term_edit -> string -> (int * int) list
(** The [(position, length)] in [s] of the occurrences of the text, as it is
    written but for the case of its letters (["berne"] finds ["Berne"], not
    ["Berné"]), in order and not overlapping. A text starting with a letter is
    not found in the middle of a word, nor one ending with a letter: ["Pair"] is
    in ["Saint-Pair"], not in ["Saint-Paire"]. *)

val edit_term : term_edit -> string -> string option
(** [edit_term e s] replaces in [s] every occurrence of the text of [e] by its
    replacement, then makes its spaces regular ({!PlaceFixText.spacing}). An
    empty replacement removes the text. [None] when the text is not in [s] or
    [s] is unchanged. *)

val rewrite :
  ?exists:(string -> bool) ->
  ?communes:FrCommunes.t ->
  ?term:term_edit ->
  rule ->
  string ->
  string option
(** The rewriting of a place by a rule, its spaces then made regular
    ({!PlaceFixText.spacing}); [exists] (none by default) is used by
    {!Dept_number}, [communes] by {!Dept_suffix}, {!Address} and {!Commune}
    (none by default: {!Commune} rewrites nothing). *)

val plan :
  ?only:Geneweb_db.Driver.istr list ->
  ?communes:FrCommunes.t ->
  ?term:term_edit ->
  Geneweb_db.Driver.base ->
  rule ->
  PlaceRename.item list
(** Every place of the base rewritten by the rule, or those of [only],
    classified by {!PlaceRename.classify}: the new string may already exist, or
    be shared by several places. The places ending with a foreign country
    ({!ends_abroad}) are left out, except for {!Term} ([term]: the term to edit,
    without which {!Term} rewrites nothing). The places of the base are read
    from the index of the dictionaries. For {!Dept_suffix}, {!Address} and
    {!Commune}, [communes] is by default {!load_communes}[ ()]. *)
