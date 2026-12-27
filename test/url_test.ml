open Alcotest
module Connection = Geneweb_http.Connection

let inet s p = Unix.ADDR_INET (Unix.inet_addr_of_string s, p)

let pp_sockaddr_ipv4 () =
  (check string) "" "127.0.0.1:2316"
    (Fmt.str "%a" Connection.pp_sockaddr (inet "127.0.0.1" 2316))

let pp_sockaddr_ipv6 () =
  (check string) "" "[::1]:2317"
    (Fmt.str "%a" Connection.pp_sockaddr (inet "::1" 2317))

let pp_sockaddr_ipv6_wildcard () =
  (check string) "" "[::]:2317"
    (Fmt.str "%a" Connection.pp_sockaddr (inet "::" 2317))

let lan_candidate_rejects_loopback () =
  (check bool) "" false (Connection.is_lan_candidate (inet "127.0.0.1" 0));
  (check bool) "" false (Connection.is_lan_candidate (inet "127.0.1.1" 0))

let lan_candidate_accepts_private_ipv4 () =
  (check bool) "" true (Connection.is_lan_candidate (inet "192.168.2.4" 0))

let lan_candidate_rejects_ipv6 () =
  (check bool) "" false (Connection.is_lan_candidate (inet "::1" 0));
  (check bool) "" false (Connection.is_lan_candidate (inet "fe80::1" 0))

let lan_candidate_rejects_unix () =
  (check bool) "" false (Connection.is_lan_candidate (Unix.ADDR_UNIX "/tmp/s"))

let lan_candidate_rejects_v4_mapped () =
  (check bool) "" false
    (Connection.is_lan_candidate (inet "::ffff:192.168.2.4" 0))

let lan_candidate_accepts_public_ipv4 () =
  (check bool) "" true (Connection.is_lan_candidate (inet "203.0.113.7" 0))

let lan_candidate_rejects_wildcard () =
  (check bool) "" false (Connection.is_lan_candidate (inet "0.0.0.0" 0))

let hostname () =
  let hostname = Geneweb_http.Header.hostname in
  (check string) "port" "localhost" (hostname "localhost:2316");
  (check string) "no port" "192.168.2.4" (hostname "192.168.2.4");
  (check string) "case" "www.example.org" (hostname "WWW.Example.org:80");
  (check string) "ipv6" "[::1]" (hostname "[::1]:2316");
  (check string) "ipv6, no port" "[::1]" (hostname "[::1]")

let is_local_host () =
  let test expected host =
    (check bool) host expected (Geneweb_http.Header.is_local_host host)
  in
  List.iter (test true)
    [
      "";
      "localhost";
      "nas";
      "nas.local";
      "nas.home";
      "nas.lan";
      "nas.home.arpa";
      "192.168.2.4";
      "127.0.0.1";
      "[::1]";
      "[::ffff:192.168.2.4]";
    ];
  List.iter (test false)
    [
      "www.example.org";
      "localhost.example.org";
      "local.example.org";
      "192.168.2.4.example.org";
    ]

let v =
  [
    ( "header-host",
      [
        test_case "hostname" `Quick hostname;
        test_case "is_local_host" `Quick is_local_host;
      ] );
    ( "server-pp_sockaddr",
      [
        test_case "ipv4" `Quick pp_sockaddr_ipv4;
        test_case "ipv6" `Quick pp_sockaddr_ipv6;
        test_case "ipv6 wildcard" `Quick pp_sockaddr_ipv6_wildcard;
      ] );
    ( "server-is_lan_candidate",
      [
        test_case "rejects loopback" `Quick lan_candidate_rejects_loopback;
        test_case "accepts private ipv4" `Quick
          lan_candidate_accepts_private_ipv4;
        test_case "rejects ipv6" `Quick lan_candidate_rejects_ipv6;
        test_case "rejects unix socket" `Quick lan_candidate_rejects_unix;
        test_case "rejects v4-mapped" `Quick lan_candidate_rejects_v4_mapped;
        test_case "accepts public ipv4" `Quick lan_candidate_accepts_public_ipv4;
        test_case "rejects wildcard" `Quick lan_candidate_rejects_wildcard;
      ] );
  ]

let () = Alcotest.run ~and_exit:false "Connection" v
