(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Value
open ExternalUtils
open Unix

let getEnv s =
  Option.map (fun x -> VStr x) (Sys.getenv_opt s)
  |> of_option

let of_result res =
  match res with
  | Ok x    -> VCtor(0, [x])
  | Error e -> VCtor(1, [e])

let ok a = of_result (Ok a)

let err_OsErr msg =
  VCtor(0, [VStr msg])

let fun_try f x =
  try f x |> ok
  with
  | Sys_error s -> of_result (Error (err_OsErr s))
  | Unix_error (e,f,s) ->
    of_result (Error (err_OsErr (Unix.error_message e)))
  | Failure s -> of_result (Error (err_OsErr s))

let int_fun_try f = int_fun (fun_try f)
let str_fun_try f = str_fun (fun_try f)

let getArgv () =
  let argv = Array.of_list !DblConfig.prog_args in
  of_list (Array.map (fun s -> VStr s) argv |> Array.to_list)

let descriptors = Hashtbl.create 32
let next_id = ref 3

let () =
  Hashtbl.add descriptors 0 Unix.stdin;
  Hashtbl.add descriptors 1 Unix.stdout;
  Hashtbl.add descriptors 2 Unix.stderr

let get_file id =
  match Hashtbl.find_opt descriptors id with
  | Some fd -> fd
  | None -> failwith "Invalid or closed file handle"

let openFile = str_fun (fun path ->
  int_fun (fun mode ->
    int_fun_try (fun perm ->
      let flags =
        match mode with
        | 0 -> [O_RDONLY]
        | 1 -> [O_WRONLY; O_CREAT]
        | 2 -> [O_RDWR; O_CREAT]
        | _ -> failwith "Invalid argument: dbl_openFile"
      in
      if !next_id = max_int then failwith "File handle IDs exhausted";
      let fd = Unix.openfile path flags perm in
      let id = !next_id in
      incr next_id;
      Hashtbl.add descriptors id fd;
      VNum id)))

let closeFile = int_fun_try (fun id ->
  let fd = get_file id in
  Hashtbl.remove descriptors id;
  Unix.close fd;
  v_unit)

let readFile = int_fun (fun id ->
  int_fun_try (fun n ->
    if n < 0 || n > Sys.max_string_length then
      failwith "Invalid byte count: dbl_readFile";
    let fd = get_file id in
    let buf = Bytes.create n in
    let c = Unix.read fd buf 0 n in
    VStr (Bytes.to_string @@ Bytes.sub buf 0 c)))

let seek = int_fun (fun id ->
  int_fun (fun pos ->
    int_fun_try (fun opt ->
      let opt =
        match opt with
        | 0 -> SEEK_SET
        | 1 -> SEEK_CUR
        | 2 -> SEEK_END
        | _ -> failwith "Invalid argument: dbl_seek"
      in
      ignore (Unix.lseek (get_file id) pos opt);
      v_unit)))

let isEof = int_fun_try (fun id ->
  let fd = get_file id in
  let curr_pos = Unix.lseek fd 0 SEEK_CUR in
  let stats = Unix.fstat fd in
  of_bool (curr_pos >= stats.st_size))

let extern_os_seq =
  [ "dbl_argv",        unit_fun getArgv;
    "dbl_getEnv",      str_fun getEnv;
    "dbl_fileExists",  str_fun (fun s -> of_bool (Sys.file_exists s));
    "dbl_isDirectory", str_fun_try (fun s -> of_bool (Sys.is_directory s));
    "dbl_isRegularFile", str_fun_try (fun s -> of_bool (Sys.is_regular_file s));
    "dbl_removeFile",    str_fun_try (fun s -> Sys.remove s; v_unit);
    "dbl_renameFile",    str_fun (fun s1 ->
      str_fun_try (fun s2 -> Sys.rename s1 s2; v_unit));
    "dbl_changeDirectory", str_fun_try (fun s -> Sys.chdir s; v_unit);
    "dbl_removeDirectory", str_fun_try (fun s -> Sys.rmdir s; v_unit);
    "dbl_makeDirectory", str_fun (fun s ->
      int_fun_try (fun i -> Sys.mkdir s i; v_unit));
    "dbl_readDirectory", str_fun_try (fun s ->
      of_list (Sys.readdir s |> Array.map (fun s -> VStr s) |> Array.to_list));
    "dbl_getCurrentDirectory", unit_fun (fun () -> VStr (Sys.getcwd ()));
    (* TODO: remove of_float after adding floats *)
    "dbl_getUnixTime", unit_fun (fun () -> VNum (Unix.time () |> Int.of_float));
    "dbl_openFile",  openFile;
    "dbl_closeFile", closeFile;
    "dbl_readFile",  readFile;
    "dbl_writeFile", int_fun (fun id -> str_fun_try (fun s ->
      let fd = get_file id in
      let buf = Bytes.of_string s in
      VNum (Unix.single_write fd buf 0 (String.length s))));
    "dbl_flush", int_fun_try (fun id -> Unix.fsync @@ get_file id; v_unit);
    "dbl_seek",  seek;
    "dbl_tell",  int_fun_try (fun id ->
      VNum (Unix.lseek (get_file id) 0 SEEK_CUR));
    "dbl_isEof",      isEof;
    "dbl_stdinFile",  unit_fun (fun _ -> VNum 0);
    "dbl_stdoutFile", unit_fun (fun _ -> VNum 1);
    "dbl_stderrFile", unit_fun (fun _ -> VNum 2)
  ] |> List.to_seq
