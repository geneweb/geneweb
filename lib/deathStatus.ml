open Config
open Def
module Driver = Geneweb_db.Driver
module Gutil = Geneweb_db.Gutil
module Iper = Driver.Iper

type row = {
  person : Driver.person;
  relative : Driver.person option;
  degree : int;
  rank : string;
}

let default_degree = 4
let max_degree conf = (2 * Cousins.max_cousin_level conf) + 3

let degree conf =
  match Util.p_getint conf.env "v" with
  | Some v when v > 0 -> min v (max_degree conf)
  | Some _ | None -> min default_degree (max_degree conf)

let rec generations sosa = if sosa <= 1 then 0 else 1 + generations (sosa / 2)

let rows conf base p =
  let lives = Lifespan.make ~today:conf.today base in
  let is_unknown p =
    Driver.get_death p = DontKnowIfDead
    && (not (Util.is_hidden p || Util.is_empty_name p))
    && (not
          (List.exists
             (fun e -> Event.attests_death e.epers_name)
             (Driver.get_pevents p)))
    && not (Lifespan.proven_dead lives p)
  in
  let name p = Driver.p_surname base p ^ " " ^ Driver.p_first_name base p in
  let row ip (up_sosa, down_br, relative) =
    let person = Util.pget conf base ip in
    if is_unknown person then
      let relative = Option.map (Util.pget conf base) relative in
      let rank =
        match relative with
        | Some r -> name r ^ " " ^ name person
        | None -> name person
      in
      let degree = generations up_sosa + List.length down_br in
      Some { person; relative; degree; rank }
    else None
  in
  CousinsDisplay.relatives conf base p
    ~level:(Cousins.max_cousin_level conf)
    ~max_deg:(degree conf)
  |> Iper.Map.bindings
  |> List.filter_map (fun (ip, link) -> row ip link)
  |> List.sort (fun a b ->
      match Int.compare a.degree b.degree with
      | 0 -> Collation.compare a.rank b.rank
      | c -> c)

let value_of_death death =
  match death with
  | NotDead -> "NotDead"
  | DeadDontKnowWhen | DeadYoung | Death _ -> "DeadDontKnowWhen"
  | OfCourseDead -> "OfCourseDead"
  | DontKnowIfDead -> "DontKnowIfDead"

let death_of_value value =
  match value with
  | "NotDead" -> Some NotDead
  | "DeadDontKnowWhen" -> Some DeadDontKnowWhen
  | "OfCourseDead" -> Some OfCourseDead
  | _ -> None

(* The key of the person goes with its index: after a rebuild of the base, the
   index may be that of another person. *)
let field base p =
  Printf.sprintf "s%s_%s"
    (Iper.to_string (Driver.get_iper p))
    (Digest.to_hex (Digest.string (Gutil.designation base p)))

let is_field k = String.length k > 33 && k.[0] = 's' && String.contains k '_'
let cap s = Utf8.capitalize_fst s

let print_root conf base p =
  let acces = (Util.acces conf base p :> string) in
  Util.hidden_env_aux conf (Util.create_env (Adef.encoded acces))

let print_degree_form conf base p =
  Output.printf conf
    {|<form class="d-flex align-items-center gap-2 my-3 d-print-none"
method="get" action="%s">|}
    conf.command;
  Util.hidden_env ~senv:false conf;
  Util.hidden_input_s conf "m" "DEATH_STATUS";
  print_root conf base p;
  Output.printf conf
    {|<label for="v">%s</label>
<input type="number" class="form-control w-auto" id="v" name="v"
value="%d" min="1" max="%d">
<button type="submit" class="btn btn-primary">%s</button>
</form>|}
    (cap (Util.transl_nth conf "degree of kinship" 0))
    (degree conf) (max_degree conf)
    (cap (Util.transl_nth conf "validate/delete" 0))

let print_row conf base { person = p; relative; _ } =
  let name = field base p in
  let sex = Util.index_of_sex (Driver.get_sex p) in
  Output.printf conf
    {|<tr><td title="%s">%s%s<span class="small text-body-secondary ms-2">%s</span></td>|}
    (Util.escape_html (Gutil.designation base p) :> string)
    (Util.referenced_person_text conf base p :> string)
    (Util.mod_ind_link conf base p (DateDisplay.short_dates_text conf base p)
      :> string)
    (match relative with
    | Some r -> "&amp; " ^ (Util.gen_person_text conf base r :> string)
    | None -> (Util.child_of_parent conf base p :> string));
  List.iter
    (fun (death, color, label) ->
      let value = value_of_death death in
      Output.printf conf
        {|<td><input type="radio" class="btn-check" name="%s" id="%s-%s"
value="%s"%s><label class="btn btn-sm btn-outline-%s w-100"
for="%s-%s">%s</label></td>|}
        name name value value
        (if death = DontKnowIfDead then " checked" else "")
        color name value (cap label))
    [
      (DontKnowIfDead, "secondary", Util.transl_nth conf "don't know" 0);
      (NotDead, "success", Util.transl_nth conf "alive" sex);
      (DeadDontKnowWhen, "danger", Util.transl_nth conf "died" sex);
      (OfCourseDead, "warning", Util.transl conf "of course dead");
    ];
  Output.print_sstring conf "</tr>\n"

let print_degree conf n =
  if n > 0 then
    Output.printf conf
      {|<tr><th colspan="5" class="bg-body-tertiary">%d %s</th></tr>|} n
      (Util.transl_nth conf "degree of kinship" (if n > 1 then 1 else 0))

let print_rows conf base rows =
  let rec loop degree rows =
    match rows with
    | [] -> ()
    | row :: rows ->
        if row.degree <> degree then print_degree conf row.degree;
        print_row conf base row;
        loop row.degree rows
  in
  loop 0 rows

let print_form conf base p rows =
  Output.printf conf {|<p>%s<br>%s</p>
<form method="post" action="%s">|}
    (cap (Util.transl_nth conf "vital status help" 0))
    (cap (Util.transl_nth conf "vital status help" 1))
    conf.command;
  Util.hidden_env ~senv:false conf;
  Util.hidden_input_s conf "m" "DEATH_STATUS_OK";
  print_root conf base p;
  Util.hidden_input_s conf "v" (string_of_int (degree conf));
  Output.printf conf
    {|<table class="table table-sm table-hover align-middle w-auto death-status">
<thead><tr><td></td><td></td><td colspan="3">
<div class="form-check form-switch">
<input type="checkbox" role="switch" class="form-check-input" id="all_alive">
<label class="form-check-label" for="all_alive">%s</label></div>
</td></tr></thead>
<tbody>|}
    (cap (Util.transl conf "all alive"));
  print_rows conf base rows;
  Output.printf conf
    {|</tbody>
<tfoot><tr class="text-center"><th class="text-start">%s%s
<span class="count-changes"></span></th><td></td>
<td class="count-alive"></td><td class="count-dead"></td>
<td class="count-sure"></td></tr></tfoot>
</table>
<button type="submit" class="btn btn-primary">%s</button>
</form>|}
    (cap (Util.transl_nth conf "modification/modifications" 1))
    (Util.transl conf ":")
    (cap (Util.transl_nth conf "validate/delete" 0))

let print conf base p =
  let title h =
    let raw = (Util.gen_person_text ~html:false conf base p :> string) in
    Util.transl_a_of_b conf
      (Util.transl conf "vital status of the relatives")
      (if h then raw else (Util.referenced_person_text conf base p :> string))
      raw
    |> Util.translate_eval |> cap |> Output.print_sstring conf
  in
  Hutil.header conf title;
  print_degree_form conf base p;
  (match rows conf base p with
  | [] ->
      Output.printf conf {|<p>%s</p>|}
        (cap (Util.transl conf "no relative of unknown vital status"))
  | rows -> print_form conf base p rows);
  Hutil.trailer conf

let update conf base rows =
  let change { person; _ } =
    match
      Option.bind (Util.p_getenv conf.env (field base person)) death_of_value
    with
    | None -> None
    | Some death ->
        let o = Driver.gen_person_of_person person in
        let p =
          if death = NotDead then { o with death } else Fixbase.set_dead death o
        in
        Driver.patch_person base p.key_index p;
        Some
          (U_Modify_person
             (Util.string_gen_person base o, Util.string_gen_person base p))
  in
  let changes = List.filter_map change rows in
  if changes <> [] then Util.commit_patches conf base;
  List.iter (fun c -> History.record conf base c "mp") changes;
  List.length changes

let print_ok conf base p =
  let asked =
    List.length
      (List.filter
         (fun (k, v) -> is_field k && death_of_value (Mutil.decode v) <> None)
         conf.env)
  in
  let saved = update conf base (rows conf base p) in
  let modifications s n =
    s ^ " "
    ^ Util.transl_nth conf "modification/modifications" (if n > 1 then 1 else 0)
  in
  if asked = 0 then Notif.info (cap (Util.transl conf "no modification"))
  else if saved = asked then
    Notif.success (modifications (string_of_int saved) saved)
  else
    Notif.warning ~mode:Notif.Dismissible
      (modifications (Printf.sprintf "%d / %d" saved asked) asked);
  let env =
    ("m", Adef.encoded "DEATH_STATUS")
    :: List.filter
         (fun (k, _) -> not (k = "m" || k = "nonce" || is_field k))
         conf.env
  in
  print (Notif.inject_pending { conf with env }) base p
