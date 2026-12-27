let extract_params name stop_char request =
  let ln = String.length name in
  let name = String.lowercase_ascii name in
  List.filter_map
    (fun x ->
      if
        String.length x >= ln
        && String.lowercase_ascii (String.sub x 0 ln) = name
      then
        let i =
          Option.value ~default:(String.length x)
            (String.index_from_opt x ln stop_char)
        in
        Some (String.sub x ln (i - ln))
      else None)
    request

let extract_param name stop_char request =
  match extract_params name stop_char request with x :: _ -> x | [] -> ""

let hostname host =
  let host = String.lowercase_ascii host in
  match String.rindex_opt host ':' with
  | Some i when not (String.contains_from host i ']') -> String.sub host 0 i
  | _ -> host

(* Domains that no site of the Internet can have: reserved for this computer or
   for the local networks, or used by the routers and never delegated. *)
let local_domains =
  [
    ".localhost";
    ".local";
    ".home.arpa";
    ".internal";
    ".home";
    ".lan";
    ".localdomain";
  ]

let is_local_host host =
  (not (String.contains host '.'))
  || String.starts_with ~prefix:"[" host
  || List.exists (fun suffix -> String.ends_with ~suffix host) local_domains
  || host = String.lowercase_ascii (Unix.gethostname ())
  ||
  match Unix.inet_addr_of_string host with
  | (_ : Unix.inet_addr) -> true
  | exception Failure _ -> false
