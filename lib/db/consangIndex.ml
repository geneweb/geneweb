type consang = Unset | Outdated | Deferred | Known of float
type entry = { consang : consang; implexes : int option }
type reader = Closed | Missing | Opened of Unix.file_descr * float

type t = {
  fname : string;
  journal : string;
  lock : string;
  unchanged : unit -> bool;
  buf : Bytes.t;
  mutable reader : reader;
}

let magic = "GnCs0002"
let size = 8
let header = 2 * size
let unset = { consang = Unset; implexes = None }
let outdated = { consang = Outdated; implexes = None }

let make ~unchanged bpath =
  {
    fname = Filename.concat bpath "consang.dat";
    journal = Filename.concat bpath "consang.todo";
    lock = Filename.concat bpath "consang.lck";
    unchanged;
    buf = Bytes.create header;
    reader = Closed;
  }

let close t =
  (match t.reader with
  | Opened (fd, _) -> Unix.close fd
  | Closed | Missing -> ());
  t.reader <- Closed

let running t = t.journal ^ ".run"

let remove t =
  close t;
  List.iter Mutil.rm [ t.fname; t.journal; running t ]

(* First word of a record: bits 0 and 1, the state of the coefficient, held by
   the second word when known; bit 2, the count held by the upper bits is
   valid. *)
let decode buf pos =
  let flags = Int32.to_int (Bytes.get_int32_be buf pos) in
  {
    consang =
      (match flags land 3 with
      | 0 -> Unset
      | 1 -> Outdated
      | 2 -> Deferred
      | _ -> Known (Int32.float_of_bits (Bytes.get_int32_be buf (pos + 4))));
    implexes = (if flags land 4 <> 0 then Some (flags lsr 3) else None);
  }

let encode buf pos e =
  let flags, x =
    match e.consang with
    | Unset -> (0, 0.)
    | Outdated -> (1, 0.)
    | Deferred -> (2, 0.)
    | Known x -> (3, x)
  in
  let flags =
    match e.implexes with
    | Some n -> flags lor 4 lor (min n 0xFFFFFFF lsl 3)
    | None -> flags
  in
  Bytes.set_int32_be buf pos (Int32.of_int flags);
  Bytes.set_int32_be buf (pos + 4) (Int32.bits_of_float x)

let filled fd buf len =
  let rec loop ofs =
    ofs = len
    ||
    let n = Unix.read fd buf ofs (len - ofs) in
    n > 0 && loop (ofs + n)
  in
  loop 0

let seek fd pos =
  ignore (Unix.LargeFile.lseek fd (Int64.of_int pos) Unix.SEEK_SET : int64)

let position i = header + (size * i)

(* The header: the magic number, then the date of the last consang as a
   float, 0 before. *)
let stamp_of buf = Int64.float_of_bits (Bytes.get_int64_be buf size)

let write_header buf stamp =
  Bytes.blit_string magic 0 buf 0 size;
  Bytes.set_int64_be buf size (Int64.bits_of_float stamp)

let read_header fd buf =
  if filled fd buf header && Bytes.sub_string buf 0 size = magic then
    Some (stamp_of buf)
  else None

let input fd buf i =
  seek fd (position i);
  if filled fd buf size then decode buf 0 else unset

let output fd buf i e =
  encode buf 0 e;
  seek fd (position i);
  ignore (Unix.write fd buf 0 size : int)

let reader t =
  (match t.reader with
  | Closed ->
      t.reader <-
        (match Unix.openfile t.fname [ Unix.O_RDONLY ] 0 with
        | exception Unix.Unix_error _ -> Missing
        | fd -> (
            match read_header fd t.buf with
            | Some stamp -> Opened (fd, stamp)
            | None ->
                Unix.close fd;
                Missing))
  | Missing | Opened _ -> ());
  t.reader

let get t i =
  match reader t with
  | Opened (fd, _) -> input fd t.buf i
  | Closed | Missing -> unset

let stamp t =
  match reader t with
  | Opened (_, stamp) when stamp > 0. -> Some stamp
  | Opened _ | Closed | Missing -> None

let write t k =
  close t;
  let buf = Bytes.create header in
  let fd =
    let fd = Unix.openfile t.fname [ Unix.O_RDWR; Unix.O_CREAT ] 0o666 in
    match read_header fd buf with
    | Some _ -> fd
    | None ->
        Unix.close fd;
        let fd =
          Unix.openfile t.fname
            [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ]
            0o666
        in
        write_header buf 0.;
        ignore (Unix.write fd buf 0 header : int);
        fd
  in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  k (input fd buf) (output fd buf)

let locked t k =
  Lock.control ~on_exn:Printexc.raise_with_backtrace ~wait:true
    ~lock_file:t.lock k

let read_journal fname =
  match In_channel.with_open_bin fname In_channel.input_all with
  | s ->
      List.init (String.length s / 4) (fun j -> String.get_int32_be s (4 * j))
  | exception Sys_error _ -> []

let journal t =
  List.rev_map Int32.to_int
    (List.rev_append (read_journal (running t)) (read_journal t.journal))

let pending t =
  let length f =
    try (Unix.LargeFile.stat f).Unix.LargeFile.st_size
    with Unix.Unix_error _ -> 0L
  in
  Int64.to_int (Int64.add (length t.journal) (length (running t))) / 4

let update t k =
  let data, trunc, roots =
    locked t @@ fun () ->
    close t;
    let roots = journal t in
    if Sys.file_exists t.journal then (
      let pending = In_channel.with_open_bin t.journal In_channel.input_all in
      Out_channel.with_open_gen
        [ Open_wronly; Open_creat; Open_append; Open_binary ] 0o666 (running t)
        (fun oc -> Out_channel.output_string oc pending);
      Mutil.rm t.journal);
    match In_channel.with_open_bin t.fname In_channel.input_all with
    | s when String.length s >= header && String.starts_with ~prefix:magic s ->
        (Bytes.of_string s, [], roots)
    | _ | (exception Sys_error _) ->
        let buf = Bytes.create header in
        write_header buf 0.;
        (buf, [ Open_trunc ], roots)
  in
  let data = ref data in
  let len = ref (Bytes.length !data) in
  let get i =
    let pos = position i in
    if pos + size > !len then unset else decode !data pos
  in
  let set i e =
    let pos = position i in
    if pos + size > Bytes.length !data then (
      let d = Bytes.make (max (pos + size) (2 * Bytes.length !data)) '\000' in
      Bytes.blit !data 0 d 0 !len;
      data := d);
    if pos + size > !len then len := pos + size;
    encode !data pos e
  in
  let save ~done_ =
    locked t @@ fun () ->
    List.iter (fun i -> set (Int32.to_int i) outdated) (read_journal t.journal);
    if done_ then write_header !data (Unix.time ());
    Out_channel.with_open_gen
      (Open_wronly :: Open_creat :: Open_binary :: trunc) 0o666 t.fname
      (fun oc -> Out_channel.output oc !data 0 !len);
    if done_ then Mutil.rm (running t)
  in
  match k get set roots with
  | r ->
      save ~done_:true;
      r
  | exception e ->
      let bt = Printexc.get_raw_backtrace () in
      save ~done_:false;
      Printexc.raise_with_backtrace e bt

let record t roots =
  match roots with
  | [] -> ()
  | roots ->
      let buf = Bytes.create (4 * List.length roots) in
      List.iteri
        (fun j i -> Bytes.set_int32_be buf (4 * j) (Int32.of_int i))
        roots;
      Out_channel.with_open_gen
        [ Open_wronly; Open_creat; Open_append; Open_binary ] 0o666 t.journal
        (fun oc -> Out_channel.output_bytes oc buf);
      locked t (fun () ->
          try write t (fun _ set -> List.iter (fun i -> set i outdated) roots)
          with Unix.Unix_error _ | Sys_error _ -> ())

let cache t k =
  try
    Lock.control
      ~on_exn:(fun _ _ -> ())
      ~wait:false ~lock_file:t.lock
      (fun () -> if t.unchanged () then write t k)
  with Unix.Unix_error _ | Sys_error _ -> ()
