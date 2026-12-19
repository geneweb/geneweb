open Alcotest
open Geneweb

let validation () =
  let pairs n = String.concat "" (List.init n (fun _ -> "a1")) in
  let check_value expected value =
    check bool value expected (Gwd_lib.Gwd_oidc.valid_p_mod value)
  in
  List.iter (check_value true) [ "zz"; "i1"; pairs 15 ];
  List.iter (check_value false) [ ""; "i"; "1i"; "I1"; pairs 16 ]

let layout () =
  let base_env = [ ("p_mod", "g1") ] in
  let base = { Config.empty with base_env } in
  let user = { base with user_p_mod = "i1" } in
  let request value = { user with env = [ ("p_mod", Adef.encoded value) ] } in
  check string "unset" "" (Util.p_mod Config.empty);
  check string "base" "g1" (Util.p_mod base);
  check string "preference" "i1" (Util.p_mod user);
  check string "override" "p2" (Util.p_mod (request "p2"));
  check string "reset" "g1" (Util.p_mod (request ""));
  check string "unchanged base" "g1" (List.assoc "p_mod" user.base_env)

let () =
  run "p_mod"
    [
      ("claim", [ test_case "validation" `Quick validation ]);
      ("layout", [ test_case "priority" `Quick layout ]);
    ]
