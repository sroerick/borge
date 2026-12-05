(** File and path helpers shared by the library and the CLI. *)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let n = in_channel_length ic in
      really_input_string ic n)

let write_file path contents =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc contents)

let skip_dirs =
  [
    "_build";
    ".git";
    ".claude";
    ".cache";
    "_opam";
    ".hg";
    "node_modules";
    "vendor";
    "backups";
  ]

(** All regular files under [dir], sorted, skipping build/vcs noise. *)
let walk_files dir =
  let rec walk acc path =
    match Sys.readdir path with
    | exception Sys_error _ -> acc
    | entries ->
        Array.fold_left
          (fun acc entry ->
            if List.mem entry skip_dirs then acc
            else
              let full = Filename.concat path entry in
              if Sys.is_directory full then walk acc full
              else full :: acc)
          acc entries
  in
  List.sort String.compare (walk [] dir)

let find_borg_files dir =
  List.filter (fun p -> Filename.check_suffix p ".borg") (walk_files dir)

let find_ocaml_files dir =
  List.filter
    (fun p -> Filename.check_suffix p ".ml" || Filename.check_suffix p ".mli")
    (walk_files dir)

let find_cmt_files dir =
  List.filter
    (fun p -> Filename.check_suffix p ".cmt" || Filename.check_suffix p ".cmti")
    (walk_files dir)

let find_dune_files dir =
  List.filter (fun p -> Filename.basename p = "dune") (walk_files dir)

(** Path relative to [root] when it is a prefix, unchanged otherwise. *)
let relative_to root path =
  let root = if Filename.check_suffix root "/" then root else root ^ "/" in
  let n = String.length root in
  if String.length path > n && String.sub path 0 n = root then
    String.sub path n (String.length path - n)
  else path

module Sha256 = Sha256
module Absent = Absent
