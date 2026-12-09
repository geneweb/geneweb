(** Unit tests for gwresync_lib and in-memory commit_patches. *)

let with_temp_dir f =
  let dir = Filename.temp_file "gwtest_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () ->
      let rec rm path =
        if Sys.is_directory path then (
          Array.iter
            (fun name -> rm (Filename.concat path name))
            (Sys.readdir path);
          Unix.rmdir path)
        else Sys.remove path
      in
      try rm dir with _ -> ())
    (fun () -> f dir)

let test_commit_patches_in_memory () =
  with_temp_dir (fun bdir ->
      let db = Geneweb_test_utils.Mock_db.create () in
      let p_id =
        Geneweb_test_utils.Mock_db.add_person db ~first_name:"John"
          ~surname:"Doe" ()
      in
      let base = Geneweb_test_utils.Mock_db.build ~bname:bdir db in
      Fun.protect
        ~finally:(fun () -> Gwdb.close_base base)
        (fun () ->
          let iper = Geneweb_test_utils.Mock_db.iper p_id in
          let p = Gwdb.poi base iper in
          let gen_p =
            { (Gwdb.gen_person_of_person p) with Def.access = Def.Private }
          in
          Gwdb.patch_person base (Gwdb.get_iper p) gen_p;
          Gwdb.commit_patches ~write_to_disk:false base;
          let p_after = Gwdb.poi base iper in
          Geneweb_test_utils.Check.bool ~pos:__POS__
            ~msg:"Gwdb.commit_patches in-memory commit retains modified access"
            true
            (Gwdb.get_access p_after = Def.Private);
          let initial_nb_real = Gwdb.nb_of_real_persons base in
          let fn1 = Gwdb.insert_string base "Alice" in
          let sn1 = Gwdb.insert_string base "New1" in
          let p1 = Gwdb.empty_person base Gwdb.dummy_iper in
          let gen_p1 =
            {
              (Gwdb.gen_person_of_person p1) with
              first_name = fn1;
              surname = sn1;
            }
          in
          let _ip1 =
            Gwdb.insert_person base gen_p1 Gwdb.no_ascend Gwdb.no_union
          in
          Gwdb.commit_patches ~write_to_disk:false base;
          let fn2 = Gwdb.insert_string base "Bob" in
          let sn2 = Gwdb.insert_string base "New2" in
          let p2 = Gwdb.empty_person base Gwdb.dummy_iper in
          let gen_p2 =
            {
              (Gwdb.gen_person_of_person p2) with
              first_name = fn2;
              surname = sn2;
            }
          in
          let _ip2 =
            Gwdb.insert_person base gen_p2 Gwdb.no_ascend Gwdb.no_union
          in
          Gwdb.commit_patches ~write_to_disk:true base;
          let final_nb_real = Gwdb.nb_of_real_persons base in
          Geneweb_test_utils.Check.int ~pos:__POS__
            ~msg:"Gwdb.commit_patches accumulates in-memory nbp delta to disk"
            (initial_nb_real + 2) final_nb_real))

let test_privacy_single_parent () =
  let test_role ~as_mother () =
    with_temp_dir (fun bdir ->
        let db = Geneweb_test_utils.Mock_db.create () in
        let parent =
          Geneweb_test_utils.Mock_db.add_person db ~first_name:"Parent"
            ~surname:"Solo" ()
        in
        let child =
          Geneweb_test_utils.Mock_db.add_person db ~first_name:"Child"
            ~surname:"Solo" ()
        in
        let _fam =
          if as_mother then
            Geneweb_test_utils.Mock_db.add_family db ~mother:parent
              ~children:[ child ] ()
          else
            Geneweb_test_utils.Mock_db.add_family db ~father:parent
              ~children:[ child ] ()
        in
        let base = Geneweb_test_utils.Mock_db.build ~bname:bdir db in
        Fun.protect
          ~finally:(fun () -> Gwdb.close_base base)
          (fun () ->
            let changed =
              Gwresync_lib.Privacy.apply_cutoff_date ~base ~cutoff_year:1900
                ~verbosity:0
            in
            let label =
              if as_mother then "mother-centric" else "father-centric"
            in
            Geneweb_test_utils.Check.bool ~pos:__POS__
              ~msg:
                (Printf.sprintf
                   "Gwresync_lib.Privacy.apply_cutoff_date handles %s single \
                    parent"
                   label)
              false changed))
  in
  test_role ~as_mother:false ();
  test_role ~as_mother:true ()

let test_preexisting_pending_patches ~fast () =
  with_temp_dir (fun dir ->
      let bdir = Filename.concat dir "test.gwb" in
      let db = Geneweb_test_utils.Mock_db.create () in
      let p_father =
        Geneweb_test_utils.Mock_db.add_person db ~first_name:"John"
          ~surname:"Doe" ()
      in
      let p_mother =
        Geneweb_test_utils.Mock_db.add_person db ~first_name:"Jane"
          ~surname:"Smith" ()
      in
      let fam =
        Geneweb_test_utils.Mock_db.add_family db ~father:p_father
          ~mother:p_mother ()
      in
      let base = Geneweb_test_utils.Mock_db.build ~bname:bdir db in
      let father_iper = Geneweb_test_utils.Mock_db.iper p_father in
      let fam_ifam = Geneweb_test_utils.Mock_db.ifam fam in
      let p = Gwdb.poi base father_iper in
      let new_occ = Gwdb.insert_string base "Architect" in
      let gen_p =
        {
          (Gwdb.gen_person_of_person p) with
          occupation = new_occ;
          access = Def.Private;
        }
      in
      Gwdb.patch_person base father_iper gen_p;
      let f = Gwdb.foi base fam_ifam in
      let new_comment = Gwdb.insert_string base "Updated marriage comment" in
      let gen_f =
        { (Gwdb.gen_family_of_family f) with comment = new_comment }
      in
      Gwdb.patch_family base fam_ifam gen_f;
      Gwdb.commit_patches ~write_to_disk:true base;
      Gwdb.close_base base;

      let patch_file = Filename.concat bdir "patches" in
      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"patches file exists on disk prior to gwresync" true
        (Sys.file_exists patch_file);

      let opts =
        {
          Gwresync_lib.default_options with
          bname = bdir;
          fast;
          no_consang = true;
          verbosity = 0;
        }
      in
      Gwresync_lib.execute opts;

      Geneweb_test_utils.Check.bool ~pos:__POS__
        ~msg:"patches file is removed after gwresync" false
        (Sys.file_exists patch_file);

      Secure.set_base_dir dir;
      Secure.add_assets dir;
      let base2 = Gwdb.open_base bdir in
      Fun.protect
        ~finally:(fun () -> Gwdb.close_base base2)
        (fun () ->
          let p2 = Gwdb.poi base2 father_iper in
          let occ2 = Gwdb.sou base2 (Gwdb.get_occupation p2) in
          Geneweb_test_utils.Check.string ~pos:__POS__
            ~msg:"persisted person occupation from pre-existing patch"
            "Architect" occ2;
          Geneweb_test_utils.Check.bool ~pos:__POS__
            ~msg:"persisted person access from pre-existing patch" true
            (Gwdb.get_access p2 = Def.Private);
          let f2 = Gwdb.foi base2 fam_ifam in
          let comment2 = Gwdb.sou base2 (Gwdb.get_comment f2) in
          Geneweb_test_utils.Check.string ~pos:__POS__
            ~msg:"persisted family comment from pre-existing patch"
            "Updated marriage comment" comment2))

let v =
  [
    ( "gwresync",
      [
        Alcotest.test_case "In-memory commit_patches" `Quick
          test_commit_patches_in_memory;
        Alcotest.test_case "Privacy single parent robustness" `Quick
          test_privacy_single_parent;
      ] );
    ( "gwresync-disk",
      [
        Alcotest.test_case "Pre-existing pending patches (fast)" `Quick
          (test_preexisting_pending_patches ~fast:true);
        Alcotest.test_case "Pre-existing pending patches (slow)" `Quick
          (test_preexisting_pending_patches ~fast:false);
      ] );
  ]
