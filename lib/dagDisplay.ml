open Config
open Def

let src = Logs.Src.create ~doc:"DagDisplay" "DAG "

module Log = (val Logs.src_log src : Logs.LOG)
module Driver = Geneweb_db.Driver
module Iper = Driver.Iper
module Server = Geneweb_http.Server
module Connection = Geneweb_http.Connection

type image_kind = Portrait | Blason

let image_alt_txt conf = function
  | Portrait -> Utf8.capitalize_fst (Util.transl_nth conf "image/images" 0)
  | Blason -> Utf8.capitalize_fst (Util.transl_nth conf "blason/blasons" 0)

(* Portrait of [p] if any, else its coat of arms, possibly inherited from
   its paternal line (same lookup as the person page, ".stop" honoured). *)
let get_image_with_size conf base p =
  match Image.get_portrait_with_size conf base p with
  | Some (src, size) -> Some (Portrait, src, size)
  | None -> (
      match Image.get_blason conf base p false with
      | Some (`Path f) when Filename.extension f = ".url" ->
          Some (Blason, `Url (Image.read_url_file f), None)
      | Some (`Path f) ->
          Some (Blason, `Path f, Image.size_from_path f |> Result.to_option)
      | Some (`Url u) -> Some (Blason, `Url u, None)
      | None -> None)

let has_image conf base p = get_image_with_size conf base p <> None

let image_normal_txt ?(kind = Portrait) conf base p fname width height =
  let image_txt = image_alt_txt conf kind in
  let s = Unix.stat fname in
  (* m=FIM resolves the (inherited) blason from the person access itself *)
  let m, k =
    match kind with
    | Portrait -> ("IM", "&k=" ^ Image.default_image_filename "portraits" base p)
    | Blason -> ("FIM", "")
  in
  let r =
    Format.sprintf
      {|<img src="%sm=%s&d=%s&%s%s"%s%s alt="%s" title="%s" style="%s %s">|}
      (Util.commd conf : Adef.escaped_string :> string)
      m
      (string_of_int
      @@ int_of_float (mod_float s.Unix.st_mtime (float_of_int max_int)))
      (Util.acces conf base p : Adef.escaped_string :> string)
      k
      (if width = 0 then "" else " width=" ^ string_of_int width)
      (if height = 0 then "" else " height=" ^ string_of_int height)
      image_txt image_txt
      (if width = 0 then "" else "max-width:" ^ string_of_int width ^ "px;")
      (if height = 0 then "" else "max-height:" ^ string_of_int height ^ "px;")
  in
  (if Util.p_getenv conf.env "cgl" = Some "on" then r
   else
     Format.sprintf {|<a href="%sm=%s&%s%s">%s</a>|}
       (Util.commd conf : Adef.escaped_string :> string)
       m
       (Util.acces conf base p : Adef.escaped_string :> string)
       k r)
  |> Adef.safe

let image_url_txt ?(kind = Portrait) conf url_p url ~width ~height =
  let width = Option.value ~default:0 width in
  let image_txt = image_alt_txt conf kind in
  let size =
    Format.sprintf "%s %s"
      (if width = 0 then "" else Format.sprintf {|width="%d"|} width)
      (if height = 0 then "" else Format.sprintf {|height="%d"|} height)
  in
  let style =
    Format.sprintf "%s%s"
      (if width = 0 then "" else "max-width:" ^ string_of_int width ^ "px;")
      (if height = 0 then "" else "max-height:" ^ string_of_int height ^ "px;")
  in
  let s =
    Format.sprintf {|<img src="%s" alt="%s" title="%s" %s style="%s">|}
      (url : Adef.escaped_string :> string)
      image_txt image_txt size style
  in
  Adef.safe
  @@
  if Util.p_getenv conf.env "cgl" = Some "on" then s
  else
    Format.sprintf {|<a href="%s">%s</a>|}
      (url_p : Adef.escaped_string :> string)
      s

let image_txt ?(reserve = false) conf base p =
  let img = Util.get_opt conf "im" true in
  Adef.safe
  @@
  if img then
    let cls = if reserve then "dag-img-slot" else "text-center" in
    let wrap inner = Printf.sprintf {|<div class="%s">%s</div>|} cls inner in
    match get_image_with_size conf base p with
    | None -> if reserve then wrap "" else ""
    | Some (kind, `Path s, size_opt) ->
        let max_w, max_h = (100, 75) in
        let w, h =
          match size_opt with
          | Some (w, h) -> Image.scale_to_fit ~max_w ~max_h ~w ~h
          | None -> (0, max_h)
        in
        wrap (image_normal_txt ~kind conf base p s w h |> Adef.as_string)
    | Some (kind, `Url url, Some (width, height)) ->
        let url_p = Util.commd conf ^^^ Util.acces conf base p in
        wrap
          (image_url_txt ~kind conf url_p (Util.escape_html url)
             ~width:(Some width) ~height
          |> Adef.as_string)
    | Some (kind, `Url url, None) ->
        let url_p = Util.commd conf ^^^ Util.acces conf base p in
        wrap
          (image_url_txt ~kind conf url_p (Util.escape_html url) ~width:None
             ~height:75
          |> Adef.as_string)
  else ""

type item = Item of Driver.person * Adef.safe_string

let string_of_item conf base = function
  | Item (p, s) ->
      Util.referenced_person_title_text conf base p
      ^^^ DateDisplay.short_dates_text conf base p
      ^^^ if (s :> string) = "" then Adef.safe "" else " " ^<^ s

let make_tree_hts conf base elem_txt vbar_txt invert set spl d =
  let set_lookup = Iper.Set.of_list set in
  let no_group = Util.p_getenv conf.env "nogroup" = Some "on" in
  let spouse_on =
    match (Util.p_getenv conf.env "sp", Util.p_getenv conf.env "spouse") with
    | Some ("off" | "0"), _ | _, Some "off" -> false
    | _, _ -> true
  in
  let nowrap ?sp inner =
    let attr =
      match sp with
      | Some ip -> {| data-sp="|} ^ Driver.Iper.to_string ip ^ {|"|}
      | None -> ""
    in
    {|<span class="text-nowrap"|} ^<^ attr ^<^ ">" ^<^ inner ^>^ "</span>"
  in
  (* A spouse hook is a Left node with no parents whose children are
     exclusively Right connectors to another Left parent: a spouse the
     DAG builder anchored with no further path in the set. The depth
     layout cannot co-position it with its partner, so it would render as
     an isolated cell. Surface hooks inline and suppress their cell; when
     both sides are hooks the lower idag stays primary. *)
  let other_left_parent cn ip =
    List.find_map
      (fun pid ->
        match d.Dag2html.dag.(Dag2html.int_of_idag pid).Dag2html.valu with
        | Left pip when pip <> ip -> Some pip
        | _ -> None)
      cn.Dag2html.pare
  in
  let is_hook_node n =
    match n.Dag2html.valu with
    | Left ip ->
        n.Dag2html.pare = [] && n.Dag2html.chil <> []
        && List.for_all
             (fun cid ->
               let cn = d.Dag2html.dag.(Dag2html.int_of_idag cid) in
               match cn.Dag2html.valu with
               | Right _ -> other_left_parent cn ip <> None
               | _ -> false)
             n.Dag2html.chil
    | _ -> false
  in
  let suppressed_hooks =
    let n_arr = d.Dag2html.dag in
    let len = Array.length n_arr in
    let rec loop i acc =
      if i = len then acc
      else
        let n = n_arr.(i) in
        let acc =
          match n.Dag2html.valu with
          | Left ip when is_hook_node n ->
              let dominated =
                List.exists
                  (fun cid ->
                    let cn = n_arr.(Dag2html.int_of_idag cid) in
                    List.exists
                      (fun pid ->
                        let pi = Dag2html.int_of_idag pid in
                        pi <> i
                        &&
                        match n_arr.(pi).Dag2html.valu with
                        | Left _ -> (not (is_hook_node n_arr.(pi))) || pi < i
                        | _ -> false)
                      cn.Dag2html.pare)
                  n.Dag2html.chil
              in
              if dominated then Iper.Set.add ip acc else acc
          | _ -> acc
        in
        loop (i + 1) acc
    in
    loop 0 Iper.Set.empty
  in
  let is_suppressed ip = Iper.Set.mem ip suppressed_hooks in
  let indi_ip n =
    match n.Dag2html.valu with Left ip -> ip | Right _ -> Driver.Iper.dummy
  in
  let vbar_txt n =
    match n.Dag2html.valu with Left ip -> vbar_txt ip | _ -> Adef.escaped ""
  in
  let phony n =
    match n.Dag2html.valu with Left ip -> is_suppressed ip | Right _ -> true
  in
  let t = Dag2html.table_of_dag phony false invert no_group d in
  if Array.length t.table = 0 then [||]
  else
    let pos = Array.make (Array.length d.Dag2html.dag) None in
    Array.iteri
      (fun i row ->
        Array.iteri
          (fun j cell ->
            match cell.Dag2html.elem with
            | Dag2html.Elem e -> pos.(Dag2html.int_of_idag e) <- Some (i, j)
            | _ -> ())
          row)
      t.Dag2html.table;
    (* A connector is local when its two Left parents share a grid row
       with no person cell between them: the layout co-positioned the
       couple and drew the bracket. Otherwise the spouse is displaced. *)
    let connector_is_local i =
      match
        List.filter
          (fun pid ->
            match d.Dag2html.dag.(Dag2html.int_of_idag pid).Dag2html.valu with
            | Left _ -> true
            | _ -> false)
          d.Dag2html.dag.(i).Dag2html.pare
      with
      | [ pa; pb ] -> (
          match
            (pos.(Dag2html.int_of_idag pa), pos.(Dag2html.int_of_idag pb))
          with
          | Some (ra, ca), Some (rb, cb) when ra = rb ->
              let lo = min ca cb and hi = max ca cb in
              let rec scan j =
                if j >= hi then true
                else
                  match t.Dag2html.table.(ra).(j).Dag2html.elem with
                  | Dag2html.Elem e -> (
                      match
                        d.Dag2html.dag.(Dag2html.int_of_idag e).Dag2html.valu
                      with
                      | Left _ -> false
                      | Right _ -> scan (j + 1))
                  | _ -> scan (j + 1)
              in
              scan (lo + 1)
          | _ -> false)
      | _ -> false
    in
    let local =
      Array.mapi
        (fun i n ->
          match n.Dag2html.valu with
          | Right _ ->
              connector_is_local i
              && not
                   (List.exists
                      (fun p ->
                        match
                          d.Dag2html.dag.(Dag2html.int_of_idag p).Dag2html.valu
                        with
                        | Left ip -> is_suppressed ip
                        | _ -> false)
                      n.Dag2html.pare)
          | _ -> false)
        d.Dag2html.dag
    in
    let local_spouse_iperse =
      let acc = ref Iper.Set.empty in
      Array.iteri
        (fun i n ->
          if local.(i) then
            List.iter
              (fun pid ->
                match
                  d.Dag2html.dag.(Dag2html.int_of_idag pid).Dag2html.valu
                with
                | Left ip -> acc := Iper.Set.add ip !acc
                | _ -> ())
              n.Dag2html.pare)
        d.Dag2html.dag;
      !acc
    in
    (* Blank every cell of every displaced connector and every suppressed
       hook: both are surfaced inline beside their partner. Connectors
       span several columns, so all their cells must be nulled. Local
       connectors are kept to preserve the bracket. *)
    Array.iter
      (fun row ->
        Array.iter
          (fun cell ->
            match cell.Dag2html.elem with
            | Dag2html.Elem e -> (
                let k = Dag2html.int_of_idag e in
                match d.Dag2html.dag.(k).Dag2html.valu with
                | Right _ when not local.(k) ->
                    cell.Dag2html.elem <- Dag2html.Nothing
                | Left ip when is_suppressed ip ->
                    cell.Dag2html.elem <- Dag2html.Nothing
                | _ -> ())
            | _ -> ())
          row)
      t.Dag2html.table;
    let align_top =
      match Util.p_getenv conf.env "m" with
      | Some ("D" | "RLM") -> true
      | _ -> false
    in
    let has_portrait ip = has_image conf base (Util.pget conf base ip) in
    let graph_has_portrait =
      align_top
      && Util.get_opt conf "im" true
      && Array.exists
           (fun n ->
             match n.Dag2html.valu with
             | Left ip -> (not (is_suppressed ip)) && has_portrait ip
             | Right _ -> false)
           d.Dag2html.dag
    in
    let spouses_of n =
      match n.Dag2html.valu with
      | Left ip ->
          if n.chil <> [] && (spouse_on || n.pare = []) && not invert then
            List.fold_left
              (fun (list, vcs) id ->
                let cn = d.Dag2html.dag.(Dag2html.int_of_idag id) in
                match cn.Dag2html.valu with
                | Left cip -> (
                    let cp = Util.pget conf base cip in
                    let adoptive () =
                      (* adopted child: the other adoptive parent *)
                      List.fold_left
                        (fun (list, vcs) r ->
                          let other =
                            if r.r_type <> Adoption then None
                            else if r.r_fath = Some ip then r.r_moth
                            else if r.r_moth = Some ip then r.r_fath
                            else None
                          in
                          match other with
                          | Some sp when not (List.mem_assoc sp list) ->
                              let ifam =
                                Array.find_opt
                                  (fun ifam ->
                                    Geneweb_db.Gutil.spouse ip
                                      (Driver.foi base ifam)
                                    = sp)
                                  (Driver.get_family (Util.pget conf base ip))
                              in
                              ((sp, ifam) :: list, vcs)
                          | _ -> (list, vcs))
                        (list, vcs) (Driver.get_rparents cp)
                    in
                    match Driver.get_parents cp with
                    | Some ifam ->
                        let cpl = Driver.foi base ifam in
                        if ip = Driver.get_father cpl then
                          if List.mem_assoc (Driver.get_mother cpl) list then
                            (list, vcs)
                          else ((Driver.get_mother cpl, Some ifam) :: list, vcs)
                        else if ip = Driver.get_mother cpl then
                          if List.mem_assoc (Driver.get_father cpl) list then
                            (list, vcs)
                          else ((Driver.get_father cpl, Some ifam) :: list, vcs)
                        else adoptive ()
                    | None -> adoptive ())
                | Right _ -> (
                    match other_left_parent cn ip with
                    | Some sp_ip
                      when (not (Iper.Set.mem sp_ip local_spouse_iperse))
                           && not (List.mem_assoc sp_ip list) ->
                        let p = Util.pget conf base ip in
                        let ifam_opt =
                          Array.fold_left
                            (fun acc ifam ->
                              if acc <> None then acc
                              else
                                let cpl = Driver.foi base ifam in
                                if Geneweb_db.Gutil.spouse ip cpl = sp_ip then
                                  Some ifam
                                else None)
                            None (Driver.get_family p)
                        in
                        ((sp_ip, ifam_opt) :: list, Iper.Set.add sp_ip vcs)
                    | _ -> (list, vcs)))
              ([], Iper.Set.empty) n.chil
          else if n.chil = [] then
            (* Childless leaf: spl (relation-path terminal spouses, e.g. m=RL
             endpoints i3/i4) has priority to keep m=RL output unchanged. When
             spl is empty (m=RLM, m=DAG) and spouse display is on, fall back to
             the database families so childless leaves still expose their
             spouses inline; spouses already in [set] are dropped downstream. *)
            let from_spl = try [ List.assq ip spl ] with Not_found -> [] in
            if from_spl <> [] then (from_spl, Iper.Set.empty)
            else if spouse_on then
              let fams = Driver.get_family (Util.pget conf base ip) in
              let len = Array.length fams in
              if len = 0 then ([], Iper.Set.empty)
              else
                let ifam = fams.(len - 1) in
                let fam = Driver.foi base ifam in
                match (Driver.get_divorce fam, Driver.get_separation fam) with
                | Def.Divorced _, _ | _, Def.Separated _ -> ([], Iper.Set.empty)
                | _ ->
                    ( [ (Geneweb_db.Gutil.spouse ip fam, Some ifam) ],
                      Iper.Set.empty )
            else ([], Iper.Set.empty)
          else ([], Iper.Set.empty)
      | _ -> ([], Iper.Set.empty)
    in
    let skip vcs ips =
      Iper.Set.mem ips set_lookup
      && (not (is_suppressed ips))
      && not (Iper.Set.mem ips vcs)
    in
    let top =
      match Util.p_getenv conf.env "top" with
      | Some ("1" | "on") -> true
      | _ -> false
    in
    let graph_has_spouse, graph_has_spouse_portrait =
      Array.fold_left
        (fun (hs, hsp) n ->
          let spouses, vcs = spouses_of n in
          let shown =
            List.filter (fun (ips, _) -> not (skip vcs ips)) spouses
          in
          ( hs || shown <> [],
            hsp
            || List.exists
                 (fun (ips, _) -> has_image conf base (Util.pget conf base ips))
                 shown ))
        (false, false) d.Dag2html.dag
    in
    let indi_txt n =
      match n.Dag2html.valu with
      | Left ip when is_suppressed ip -> Adef.safe ""
      | Left ip ->
          let p = Util.pget conf base ip in
          let spouses, via_connector_iperse = spouses_of n in
          let shown =
            List.filter
              (fun (ips, _) -> not (skip via_connector_iperse ips))
              spouses
          in
          let block ?sp ~head ~img_first ~reserve pe =
            let line =
              nowrap ?sp (head ^^^ string_of_item conf base (elem_txt pe))
            in
            let img = image_txt ~reserve conf base pe in
            if img_first then img ^^^ line else line ^^^ img
          in
          let spouse (ips, ifamo) =
            let ps = Util.pget conf base ips in
            let auth =
              Util.authorized_age conf base p
              && Util.authorized_age conf base ps
            in
            let md =
              match ifamo with
              | Some ifam when auth ->
                  DateDisplay.short_marriage_date_text conf base
                    (Driver.foi base ifam) p ps
              | _ -> Adef.safe ""
            in
            (* [data-sp] lets dagSvg.js join the cells showing the same
               spouse, e.g. the two wives of one man on a relation path. *)
            "<br>"
            ^<^ block ~sp:ips
                  ~head:(("&amp;" ^<^ md) ^>^ " ")
                  ~img_first:false ~reserve:graph_has_spouse_portrait ps
          in
          let main =
            block ~head:(Adef.safe "") ~img_first:true
              ~reserve:graph_has_portrait p
          in
          let txt =
            List.fold_left (fun txt sp -> txt ^^^ spouse sp) main shown
          in
          let spouse_shown_elsewhere =
            Array.exists
              (fun ifam ->
                Iper.Set.mem
                  (Geneweb_db.Gutil.spouse ip (Driver.foi base ifam))
                  set_lookup)
              (Driver.get_family p)
          in
          if
            shown <> [] || (not graph_has_spouse)
            || ((not top) && spouse_shown_elsewhere)
          then txt
          else
            let slot =
              if graph_has_spouse_portrait then
                Adef.safe {|<div class="dag-img-slot"></div>|}
              else Adef.safe ""
            in
            (txt ^>^ "<br>&nbsp;") ^^^ slot
      | Right _ -> Adef.safe "&nbsp;"
    in
    Dag2html.html_table_struct indi_ip indi_txt vbar_txt phony d t

type 'a env =
  | Vbool of bool
  | Vcnt of int ref
  | Vdcell of (int * Dag2html.align * Adef.safe_string Dag2html.table_data)
  | Vdline of int
  | Vint of int
  | Vsstring of Adef.safe_string
  | Vestring of Adef.escaped_string
  | Vind of Driver.person
  | Vother of 'a
  | Vnone
  | Vvars of (string * string) list ref

let get_env v env = try Templ.Env.find v env with Not_found -> Vnone
let get_vother = function Vother x -> Some x | _ -> None
let set_vother x = Vother x

let eval_predefined_apply f vl =
  let vl =
    List.map
      (function
        | Templ.VVstring "" -> (
            match f with
            | "min" -> max_int
            | "max" -> 0 - max_int
            | _ -> raise Not_found)
        | VVstring s -> int_of_string s
        | _ -> raise Not_found)
      vl
  in
  let f, first_element, l =
    match (f, vl) with
    | "min", s :: sl -> (min, s, sl)
    | "max", s :: sl -> (max, s, sl)
    | _ -> raise Not_found
  in
  try
    let m = List.fold_left (fun acc s -> f acc s) first_element l in
    string_of_int m
  with Failure _ ->
    Log.warn (fun k -> k "Incorrect parameter for eval_predefined_apply");
    raise Not_found

let parents_access_aux conf base td get_parent =
  match td with
  | Dag2html.TDitem (ip, _, _) | Dag2html.TDtext (ip, _) -> (
      match Driver.get_parents (Driver.poi base ip) with
      | Some ifam ->
          let cpl = Driver.foi base ifam in
          Templ.VVstring
            (Util.acces conf base (Driver.poi base (get_parent cpl)) :> string)
      | None -> VVstring "")
  | _ -> VVstring ""

let find_sibling_aux base td next_or_prev =
  match td with
  | Dag2html.TDitem (ip, _, _) | Dag2html.TDtext (ip, _) -> (
      match Driver.get_parents (Driver.poi base ip) with
      | Some ifam -> (
          let sib = Driver.get_children (Driver.foi base ifam) in
          (* TODO Ocaml 5.1+: use Array.find_index *)
          let rec find_idx i =
            if i >= Array.length sib then None
            else if sib.(i) = ip then Some i
            else find_idx (i + 1)
          in
          match (find_idx 0, next_or_prev) with
          | Some idx, true when idx < Array.length sib - 1 -> Some sib.(idx + 1)
          | Some idx, false when idx >= 1 -> Some sib.(idx - 1)
          | _ -> None)
      | None -> None)
  | _ -> None

let sibling_access_aux conf base td next_or_prev =
  match find_sibling_aux base td next_or_prev with
  | Some s_ip ->
      Templ.VVstring (Util.acces conf base (Driver.poi base s_ip) :> string)
  | None -> raise Not_found

let track_set_var name =
  let name =
    if name <> "" && name.[0] = ' ' then
      String.sub name 1 (String.length name - 1)
    else name
  in
  if not (List.mem name !GWPARAM.set_vars) then
    GWPARAM.set_vars := name :: !GWPARAM.set_vars

let eval_vars_var lv name = function
  | None ->
      track_set_var name;
      Templ.VVstring (List.assoc name !lv)
  | Some value ->
      if List.mem_assoc name !lv then lv := List.remove_assoc name !lv;
      lv := (name, value) :: !lv;
      track_set_var name;
      Templ.VVstring ""

let rec eval_var conf base env _xx _loc = function
  | [ "browsing_with_sosa_ref" ] -> (
      match (Util.p_getenv conf.env "pz", Util.p_getenv conf.env "nz") with
      | Some _, Some _ -> Templ.VVbool true
      | _, _ -> VVbool false)
  | [ "cell_nbr" ] -> (
      match get_env "cell_nbr" env with
      | Vint i -> Templ.VVstring (string_of_int i)
      | _ -> raise Not_found)
  | "dag_cell" :: sl -> (
      match get_env "dag_cell" env with
      | Vdcell dcell -> eval_dag_cell_var conf base env dcell sl
      | _ -> raise Not_found)
  | [ "head_title" ] -> (
      match get_env "p_title" env with
      | Vsstring s -> VVstring (s :> string)
      | _ -> VVstring "")
  | [ "is_first" ] -> (
      match get_env "first" env with Vbool b -> VVbool b | _ -> VVbool false)
  | [ "is_last" ] -> (
      match get_env "last" env with Vbool b -> VVbool b | _ -> VVbool false)
  | [ "line_nbr" ] -> (
      match get_env "line_nbr" env with
      | Vint i -> VVstring (string_of_int i)
      | _ -> raise Not_found)
  | [ "link_next" ] -> (
      match get_env "next_txt" env with
      | Vestring s -> VVstring (s :> string)
      | _ -> VVstring "")
  | [ "permalink" ] ->
      VVstring (Permalink.script conf (Permalink.query conf base) :> string)
  | [ "person_index" ] -> (
      match Util.find_person_in_env conf base "" with
      | Some p -> VVstring (Driver.Iper.to_string (Driver.get_iper p))
      | None -> VVstring "")
  (* person_index.x -> i=, p=, n=, oc= *)
  (* person_index.1 -> i1=, p1=, n1=, oc1= *)
  (* person_index.2 -> i2=, p2=, n2=, oc2= *)
  (* person_index.e -> ei=, ep=, en=, eoc= *)
  (* same thing in perso.ml, but differences! *)
  | [ "person_index"; x; sl ] -> (
      let find_person =
        match x with
        | "e" -> Util.find_person_in_env_pref
        | _ -> Util.find_person_in_env
      in
      let s = if x = "x" then "" else x in
      match find_person conf base s with
      | Some p ->
          let auth = Util.authorized_age conf base p in
          let ep = (p, auth) in
          eval_person_field_var conf base env ep sl
      | None -> (
          match Util.p_getenv conf.env s with
          | Some s when Option.is_some (int_of_string_opt s) ->
              let p = Driver.poi base (Driver.Iper.of_string s) in
              let auth = Util.authorized_age conf base p in
              let ep = (p, auth) in
              eval_person_field_var conf base env ep sl
          | _ -> VVstring ""))
  | [ "person_index"; x ] -> (
      let find_person =
        match x with
        | "e" -> Util.find_person_in_env_pref
        | _ -> Util.find_person_in_env
      in
      let s = if x = "x" then "" else x in
      match find_person conf base s with
      | Some p -> VVstring (Driver.Iper.to_string (Driver.get_iper p))
      | None -> VVstring "")
  | [ "get_var"; name ] -> (
      match get_env "vars" env with
      | Vvars lv -> eval_vars_var lv name None
      | _ -> VVstring "")
  | [ "set_var"; name; value ] -> (
      match get_env "vars" env with
      | Vvars lv -> eval_vars_var lv name (Some value)
      | _ -> raise Not_found)
  | [ "anc_limit" ] -> VVstring (string_of_int (Util.limit_anc conf))
  | [ "desc_limit" ] -> VVstring (string_of_int (Util.limit_desc conf))
  | [ "anc_tree_limit" ] -> VVstring (string_of_int (Util.limit_anc_tree conf))
  | [ "desc_tree_limit" ] ->
      VVstring (string_of_int (Util.limit_desc_tree conf))
  (* TODO set real values *)
  | [ ("anc_v_max" | "desc_v_max") ] -> VVstring "10"
  | _ -> raise Not_found

and eval_person_field_var _conf base _env (p, pauth) = function
  | "surname" when pauth ->
      VVstring
        (Util.escape_html (Driver.sou base (Driver.get_surname p)) :> string)
  | "first_name" when pauth ->
      VVstring
        (Util.escape_html (Driver.sou base (Driver.get_first_name p)) :> string)
  | _ -> raise Not_found

and eval_dag_cell_var conf base env (colspan, align, td) sl =
  let dashed, td =
    match td with TDdashed td -> (true, td) | td -> (false, td)
  in
  match sl with
  | [ "is_dashed" ] -> VVbool dashed
  | [ "access" ] -> (
      match td with
      | TDtext (ip, _s) ->
          VVstring (Util.acces conf base (Driver.poi base ip) :> string)
      | _ -> VVstring "")
  | [ "align" ] -> (
      match align with
      | LeftA -> VVstring conf.left
      | CenterA -> VVstring "center"
      | RightA -> VVstring conf.right)
  | [ "bar_link" ] ->
      VVstring
        (match td with
        | TDbar (Some s) -> (s : Adef.escaped_string :> string)
        | _ -> "")
  | [ "colspan" ] -> VVstring (string_of_int colspan)
  | [ "father"; "access" ] -> parents_access_aux conf base td Driver.get_father
  | [ "flags" ] -> (
      match td with
      | TDitem (_ip, _s, t) -> VVstring (t : Adef.safe_string :> string)
      | _ -> VVstring "")
  | [ "has_next_sibling" ] -> (
      match find_sibling_aux base td true with
      | Some _ -> VVbool true
      | None -> VVbool false)
  | [ "has_prev_sibling" ] -> (
      match find_sibling_aux base td false with
      | Some _ -> VVbool true
      | None -> VVbool false)
  | [ "index" ] -> (
      match td with
      | TDitem (ip, _, _) | TDtext (ip, _) ->
          VVstring (Driver.Iper.to_string ip)
      | _ -> VVstring "")
  | [ "is_bar" ] -> VVbool (match td with TDbar _ -> true | _ -> false)
  | [ "is_hr" ] -> (
      match td with
      | TDhr RightA | TDhr LeftA | TDhr CenterA -> VVbool true
      | _ -> VVbool false)
  | [ "is_hr_center" ] -> (
      match td with TDhr CenterA -> VVbool true | _ -> VVbool false)
  | [ "is_hr_left" ] -> (
      match td with TDhr LeftA -> VVbool true | _ -> VVbool false)
  | [ "is_hr_right" ] -> (
      match td with TDhr RightA -> VVbool true | _ -> VVbool false)
  | [ "is_nothing" ] -> VVbool (td = TDnothing)
  | [ "item" ] -> (
      match td with
      | TDitem (_ip, s, _t) -> VVstring (s : Adef.safe_string :> string)
      | _ -> VVstring "")
  | [ "mother"; "access" ] -> parents_access_aux conf base td Driver.get_mother
  | [ "next_sibling"; "access" ] -> sibling_access_aux conf base td true
  | [ "prev_sibling"; "access" ] -> sibling_access_aux conf base td false
  | [ "text" ] -> (
      match td with
      | TDtext (_ip, s) -> VVstring (s : Adef.safe_string :> string)
      | _ -> VVstring "")
  | [ "get_var"; name ] -> (
      match get_env "vars" env with
      | Vvars lv -> eval_vars_var lv name None
      | _ -> VVstring "")
  | [ "set_var"; name; value ] -> (
      match get_env "vars" env with
      | Vvars lv -> eval_vars_var lv name (Some value)
      | _ -> raise Not_found)
  | _ -> raise Not_found

let rec print_foreach _conf hts print_ast _eval_expr env () _loc s sl _el al =
  match s :: sl with
  | [ "dag_cell" ] -> print_foreach_dag_cell hts print_ast env al
  | [ "dag_line" ] -> print_foreach_dag_line print_ast env hts al
  | _ -> raise Not_found

and print_foreach_dag_cell hts print_ast env al =
  match get_env "dag_line" env with
  | Vdline i ->
      for j = 0 to Array.length hts.(i) - 1 do
        let env =
          Templ.Env.(
            env
            |> add "dag_cell" (Vdcell hts.(i).(j))
            |> add "cell_nbr" (Vint j)
            |> add "first" (Vbool (j = 0))
            |> add "last" (Vbool (j = Array.length hts.(i) - 1)))
        in
        List.iter (print_ast env ()) al
      done
  | _ -> raise Not_found

and print_foreach_dag_line print_ast env hts al =
  for i = 0 to Array.length hts - 1 do
    let env =
      Templ.Env.(
        env |> add "dag_line" (Vdline i) |> add "line_nbr" (Vint i)
        |> add "first" (Vbool (i = 0))
        |> add "last" (Vbool (i = Array.length hts - 1)))
    in
    List.iter (print_ast env ()) al
  done

let print_dag_page conf base page_title hts next_txt =
  let p =
    match Util.find_person_in_env conf base "" with
    | Some p -> p
    | None -> Driver.poi base Driver.Iper.dummy
  in
  let env =
    Templ.Env.empty |> Templ.Env.add "p" (Vind p)
    |> Templ.Env.add "p_auth" (Vbool (Util.authorized_age conf base p))
    |> Templ.Env.add "count" (Vcnt (ref 0))
    |> Templ.Env.add "count1" (Vcnt (ref 0))
    |> Templ.Env.add "count2" (Vcnt (ref 0))
    |> Templ.Env.add "count3" (Vcnt (ref 0))
    |> Templ.Env.add "vars" (Vvars (ref []))
    |> Templ.Env.add "p_title" (Vsstring page_title)
    |> Templ.Env.add "next_txt" (Vestring next_txt)
  in
  let ifun =
    Templ.
      {
        eval_var = eval_var conf base;
        eval_transl = (fun _ -> Templ.eval_transl conf);
        eval_predefined_apply = (fun _ -> eval_predefined_apply);
        get_vother;
        set_vother;
        print_foreach = print_foreach conf hts;
      }
  in
  Templ.output conf ifun env () "dag"

let mark_adopted adopted hts =
  if Driver.Iper.Set.is_empty adopted then hts
  else
    Array.map
      (Array.map (function
        | colspan, align, Dag2html.TDitem (ip, s, f)
          when (f :> string) = "" && Driver.Iper.Set.mem ip adopted ->
            (colspan, align, Dag2html.TDitem (ip, s, Adef.safe "adopted"))
        | cell -> cell))
      hts

let make_and_print_dag conf base elem_txt vbar_txt invert set spl page_title
    next_txt =
  let d = Dag.make_dag conf base set in
  let hts = make_tree_hts conf base elem_txt vbar_txt invert set spl d in
  let hts = mark_adopted (Dag.adopted conf base set) hts in
  print_dag_page conf base page_title hts next_txt

let print _conn conf base =
  let set = Dag.get_dag_elems conf base in
  let elem_txt p = Item (p, Adef.safe "") in
  let vbar_txt _ = Adef.escaped "" in
  let invert = Util.p_getenv conf.env "invert" = Some "on" in
  let page_title =
    Util.transl conf "tree" |> Utf8.capitalize_fst |> Adef.safe
  in
  make_and_print_dag conf base elem_txt vbar_txt invert set [] page_title
    (Adef.escaped "")
