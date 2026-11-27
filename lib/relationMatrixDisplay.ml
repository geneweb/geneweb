open Config
open RelationMatrix
module Driver = Geneweb_db.Driver
module Sosa = Geneweb_sosa
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection

(* Afficher une cellule de la matrice *)
let print_matrix_cell conf base tstab persons i j cell_storage n =
  let person_i = persons.(i) in
  let person_j = persons.(j) in
  let iper_i = Driver.get_iper person_i in
  let iper_j = Driver.get_iper person_j in
  if i = j then (
    Output.printf conf {|<td class="rm-diag" data-id="§%s_§%s">—</td>|}
      (Driver.Iper.to_string iper_i)
      (Driver.Iper.to_string iper_j);
    Sosa.zero)
  else
    let cell_data_opt =
      if j > i then (
        match triangular_get cell_storage i j n with
        | Some cached -> Some cached
        | None ->
            let data = compute_cell_data base tstab person_i person_j in
            triangular_set cell_storage i j n data;
            data)
      else
        match triangular_get cell_storage j i n with
        | None -> None
        | Some original_cell -> create_inverted_cell_data original_cell
    in
    match cell_data_opt with
    | None ->
        Output.printf conf
          {|<td class="rm-cell" data-id="§%s_§%s">
            <span class="text-body-secondary">—</span>
          </td>|}
          (Driver.Iper.to_string iper_i)
          (Driver.Iper.to_string iper_j);
        Sosa.zero
    | Some cell_data -> (
        match find_shortest_path cell_data.paths with
        | None ->
            Output.print_sstring conf {|<td class="rm-cell">—</td>|};
            Sosa.zero
        | Some shortest ->
            let cell_content =
              let pct = format_percentage_for_cell conf cell_data.coeff in
              Printf.sprintf "<small>%d/%d</small><br><b>%s</b>%s"
                shortest.Relation.l1 shortest.Relation.l2
                (links_count conf cell_data.total)
                (if pct = "" then "" else "<br><small>" ^ pct ^ "</small>")
            in
            let relationship_url =
              make_relationship_link conf base (MatrixLink (person_i, person_j))
            in
            let tooltip_text =
              make_tooltip_text conf base person_i person_j shortest
                cell_data.total cell_data.coeff
            in
            Output.printf conf
              {|
<td class="rm-cell" data-id="§%s_§%s" title="%s" data-url="%s"
    data-bs-toggle="tooltip" data-bs-html="true" data-bs-placement="top">%s</td>|}
              (Driver.Iper.to_string iper_i)
              (Driver.Iper.to_string iper_j)
              (String.map (function '"' -> '\'' | c -> c) tooltip_text)
              relationship_url cell_content;
            cell_data.total)

(* Afficher les en-têtes de colonnes *)
let print_matrix_headers conf persons =
  let n = Array.length persons in
  Output.print_sstring conf {|<tr><th class="border-top-0" colspan="2"></th>|};
  for j = 0 to n - 1 do
    let iper_j = Driver.get_iper persons.(j) in
    Output.printf conf
      {|<th class="text-center rm-thead" data-id="§%s_">
         <span class="badge rounded-pill text-bg-light border">%d</span>
       </th>|}
      (Driver.Iper.to_string iper_j)
      (j + 1)
  done;
  Output.printf conf {|<th class="text-center rm-thead" title="%s">Σ</th></tr>|}
    (Util.transl_nth conf "relationship link/relationship links" 1)

(* Afficher une ligne de la matrice *)
let print_matrix_row conf base tstab persons i cell_storage n =
  let person = persons.(i) in
  let iper_i = Driver.get_iper person in
  Output.print_sstring conf "<tr>";
  Output.printf conf
    {|<th class="rm-head text-center" data-id="§%s_">
    <span class="badge rounded-pill text-bg-light border">%d</span>
  </th>
  <th class="rm-head" data-id="§%s_">%s%s</th>|}
    (Driver.Iper.to_string iper_i)
    (i + 1)
    (Driver.Iper.to_string iper_i)
    (Util.referenced_person_text conf base person :> string)
    (Util.mod_ind_link conf base person
       (DateDisplay.short_dates_text conf base person)
      :> string);
  let sum = ref Sosa.zero in
  for j = 0 to n - 1 do
    sum :=
      Sosa.add !sum
        (print_matrix_cell conf base tstab persons i j cell_storage n)
  done;
  Output.printf conf {|<td class="rm-sum" data-id="§%s_">%s</td></tr>|}
    (Driver.Iper.to_string iper_i)
    (links_count conf !sum)

(* Point d'entrée principal pour l'affichage de la matrice *)
let print_matrix_table conf base persons =
  let n = Array.length persons in
  let tstab = Util.create_topological_sort conf base in
  let cell_storage = RelationMatrix.create_triangular_matrix n in
  Output.print_sstring conf
    {|<div class="d-flex justify-content-center">
      <table class="table table-sm w-auto mt-2" id="rm-table">
        <tbody>|};
  print_matrix_headers conf persons;
  for i = 0 to n - 1 do
    print_matrix_row conf base tstab persons i cell_storage n
  done;
  Output.print_sstring conf "</tbody></table></div>";
  let json_data =
    RelationMatrix.matrix_to_json conf base persons cell_storage n
  in
  let json_string = Yojson.Safe.to_string json_data in
  Output.print_sstring conf
    {|
<div class="modal fade" id="rmModal" tabindex="-1" role="dialog"
     aria-labelledby="rmModalBody" aria-hidden="true">
  <div class="modal-dialog modal-dialog-scrollable" role="document">
    <div class="modal-content">
      <div class="modal-body" id="rmModalBody"></div>
    </div>
  </div>
</div>|};
  Output.printf conf
    {|<script>
window.rmData = %s;
window.getRmCellData = function(i, j) {
  if (i > j) { var tmp = i; i = j; j = tmp; }
  var key = i + '_' + j;
  return window.rmData.cells[key];
};
console.log('Matrix data loaded:', Object.keys(window.rmData.cells).length, 'cells');
</script>|}
    json_string

let print_legend conf =
  Output.printf conf
    {|<a class="btn btn-sm btn-outline-secondary" id="rm-help" role="button" tabindex="0"
  aria-label="%s"><i class="fa fa-info fa-fw" aria-hidden="true"></i></a>
<template>
  <div class="d-flex align-items-center gap-2">
    <div class="text-end text-nowrap lh-sm">
      <small>%s</small><br><b>%s</b><br><small>%s</small>
    </div>
    <div class="rm-sample px-2 py-1 lh-sm">
      <small>3/2</small><br><b>2</b><br><small>%s</small>
    </div>
  </div>
</template>|}
    (Util.transl conf "legend" |> Utf8.capitalize_fst)
    (Util.transl_nth conf "relationship table" 3)
    (Util.transl_nth conf "relationship link/relationship links" 1)
    (Util.transl_nth conf "relationship coefficient/percentage" 1)
    (format_percentage_for_cell conf 0.0625)

let print _conn conf base =
  let pl = List.map snd (Util.find_persons_in_env conf base) in
  let title_text =
    Util.transl_nth conf "relationship table" 2 |> Utf8.capitalize_fst
  in
  let title _ = Output.print_sstring conf title_text in
  Hutil.header_without_title ~title ~query:(Permalink.query conf base) conf;
  let tp_link conf =
    let base_url = (Util.commd conf :> string) in
    let other_params =
      List.filter_map
        (fun (k, v) ->
          if k <> "m" then Some (k ^ "=" ^ Adef.as_string v) else None)
        conf.env
    in
    base_url ^ "m=TP&v=updRLM&" ^ String.concat "&" other_params
  in
  Output.printf conf
    {|<div class="d-flex flex-wrap align-items-center">
<h1 class="mb-0">%s</h1>
<div class="d-flex align-items-center ms-auto">|}
    title_text;
  print_legend conf;
  Output.printf conf
    {|<a href="%s" class="btn btn-sm btn-outline-primary ms-2">
  <i class="fas fa-edit me-1" aria-hidden="true"></i>%s</a>
</div></div>|}
    (tp_link conf)
    (Util.transl_nth conf "add/clear/show/edit the graph" 3
    |> Utf8.capitalize_fst);
  (if List.length pl >= 2 then
     let persons = Array.of_list pl in
     print_matrix_table conf base persons);
  Hutil.trailer conf
