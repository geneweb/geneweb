type source = { ic : in_channel; file : string }

module Heap = Pqueue.Make (struct
  type t = string * source

  let leq (a, _) (b, _) = String.compare a b <= 0
end)

type reader = { mutable heap : Heap.t; sources : source list; count : int }

(* A block of lines, sorted, written to a new temporary file. *)
let write_block tmp_dir block_lines =
  let a = Array.of_list block_lines in
  Array.sort String.compare a;
  let file, oc =
    Filename.open_temp_file ~mode:[ Open_binary ] ~temp_dir:tmp_dir "block"
      ".txt"
  in
  Array.iter
    (fun l ->
      output_string oc l;
      output_char oc '\n')
    a;
  close_out oc;
  file

let open_source file = { ic = open_in_bin file; file }

let push heap src =
  match In_channel.input_line src.ic with
  | Some l -> Heap.add (l, src) heap
  | None ->
      close_in src.ic;
      heap

let sorted ~tmp_dir ?(block = 128 * 1024 * 1024) ?(progress = fun _ _ -> ())
    ~normalise file =
  let size = (Unix.stat file).Unix.st_size in
  In_channel.with_open_text file @@ fun ic ->
  (* [n] lines read, [count] kept, [bytes] read *)
  let rec read blocks block_lines block_bytes n bytes count =
    match In_channel.input_line ic with
    | None ->
        let blocks =
          if block_lines = [] then blocks
          else write_block tmp_dir block_lines :: blocks
        in
        (blocks, count)
    | Some l -> (
        let bytes = bytes + String.length l + 1 in
        if n land 0xffff = 0 then progress bytes size;
        match normalise l with
        | None -> read blocks block_lines block_bytes (n + 1) bytes count
        | Some l ->
            let block_bytes = block_bytes + String.length l + 1 in
            if block_bytes >= block then
              read
                (write_block tmp_dir (l :: block_lines) :: blocks)
                [] 0 (n + 1) bytes (count + 1)
            else
              read blocks (l :: block_lines) block_bytes (n + 1) bytes
                (count + 1))
  in
  let blocks, count = read [] [] 0 0 0 0 in
  progress size size;
  let sources = List.rev_map open_source blocks in
  { heap = List.fold_left push Heap.empty sources; sources; count }

let lines r = r.count

let next r =
  if Heap.is_empty r.heap then None
  else
    let (l, src), heap = Heap.take r.heap in
    r.heap <- push heap src;
    Some l

let close r =
  List.iter
    (fun src ->
      close_in_noerr src.ic;
      try Sys.remove src.file with Sys_error _ -> ())
    r.sources

let compare r1 r2 ~lost ~added =
  let rec loop l1 l2 =
    match (l1, l2) with
    | None, None -> ()
    | Some a, None ->
        lost a;
        loop (next r1) None
    | None, Some b ->
        added b;
        loop None (next r2)
    | Some a, Some b ->
        let c = String.compare a b in
        if c = 0 then loop (next r1) (next r2)
        else if c < 0 then (
          lost a;
          loop (next r1) l2)
        else (
          added b;
          loop l1 (next r2))
  in
  Fun.protect
    ~finally:(fun () ->
      close r1;
      close r2)
    (fun () -> loop (next r1) (next r2))
