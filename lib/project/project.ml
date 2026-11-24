(** Spec tree: root discovery, inline expansion, and orphan detection.

    A .borg file belongs to the tree when some other .borg file inlines it
    via (inline "path"). A root has no parent and does not declare
    (no-inline). A file with no parent that *does* declare (no-inline) is a
    deliberate standalone sub-spec, not an orphan. *)

open Borge_lang

type error =
  | File_not_found of string
  | Parse_error of string * string
  | Cycle_detected of string list

type tree = {
  path : string;                 (** as given, relative to the walk root *)
  name : string option;          (** project name from the root form *)
  children : tree list;
}

(** Lexical normalization to an absolute path without requiring existence. *)
let norm path =
  let abs = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  String.split_on_char '/' abs
  |> List.filter (fun s -> s <> "" && s <> ".")
  |> String.concat "/"
  |> fun p -> "/" ^ p

let project_name (file : Ast.file) =
  List.find_map
    (fun (swc : Ast.sexp_with_comments) ->
      match swc.node with
      | Ast.List (_, Ast.Atom (_, "project") :: Ast.Atom (_, name) :: _) -> Some name
      | Ast.List (_, Ast.Atom (_, "project") :: Ast.String (_, sv) :: _) ->
          Some
            (match sv with
            | Ast.Quoted q -> q.q_content
            | Ast.Verbatim v -> v.v_content)
      | _ -> None)
    file.top_level

(** Sections anywhere in the file, matching 1.0: a project form's children
    count, and subsections count on their own. *)
let rec count_sections_sexp = function
  | Ast.List (_, Ast.Atom (_, kind) :: _)
    when List.mem kind [ "section"; "subsection"; "subsubsection" ] ->
      1
  | Ast.List (_, children) ->
      List.fold_left (fun acc s -> acc + count_sections_sexp s) 0 children
  | _ -> 0

let count_sections (file : Ast.file) =
  List.fold_left
    (fun acc (swc : Ast.sexp_with_comments) ->
      acc + count_sections_sexp swc.node)
    0 file.top_level

let string_of_string_value = function
  | Ast.Quoted q -> q.q_content
  | Ast.Verbatim v -> v.v_content

let rec inline_paths (sexp : Ast.sexp) acc =
  match sexp with
  | Ast.List (_, Ast.Atom (_, "inline") :: Ast.Atom (_, filename) :: _) ->
      filename :: acc
  | Ast.List (_, Ast.Atom (_, "inline") :: Ast.String (_, sv) :: _) ->
      string_of_string_value sv :: acc
  | Ast.List (_, children) -> List.fold_left (fun a c -> inline_paths c a) acc children
  | _ -> acc

let file_inline_paths (file : Ast.file) =
  List.concat_map (fun (swc : Ast.sexp_with_comments) -> List.rev (inline_paths swc.node [])) file.top_level

let rec sexp_has_no_inline (sexp : Ast.sexp) =
  match sexp with
  | Ast.List (_, [ Ast.Atom (_, "no-inline") ]) -> true
  | Ast.List (_, children) -> List.exists sexp_has_no_inline children
  | _ -> false

let has_no_inline (file : Ast.file) =
  List.exists
    (fun (swc : Ast.sexp_with_comments) -> sexp_has_no_inline swc.node)
    file.top_level

let parse_file path =
  let input = Util.read_file path in
  Parse.parse_file input

(** Resolve an inline path against the directory of its referencing file,
    keeping the result relative to the walk root. [norm] is for comparison
    only; expanding to an absolute path here anchored children at the
    process cwd instead of the project root, which broke book chapter
    collection on a tree outside the cwd. *)
let resolve_inline parent path = Filename.concat (Filename.dirname parent) path

let referenced_paths dir =
  List.concat_map
    (fun file ->
      match parse_file file with
      | file_ast ->
          List.map
            (fun p -> norm (resolve_inline file p))
            (file_inline_paths file_ast)
      | exception _ -> [])
    (Util.find_borg_files dir)
  |> List.sort_uniq String.compare

let has_inlines (file : Ast.file) = file_inline_paths file <> []

let find_roots dir =
  let files = Util.find_borg_files dir in
  let referenced = referenced_paths dir in
  List.filter (fun path -> not (List.mem (norm path) referenced)) files

let rec build_tree ?(stack = []) path =
  let here = norm path in
  if List.mem here stack then Error (Cycle_detected (List.rev (here :: stack)))
  else
    match parse_file path with
    | exception Sys_error _ -> Error (File_not_found path)
    | exception Error.Parse_error e ->
        Error (Parse_error (path, Printf.sprintf "%d:%d: %s" e.line e.column e.message))
    | file_ast ->
        let rec children acc = function
          | [] -> Ok (List.rev acc)
          | rel :: rest -> (
              match build_tree ~stack:(here :: stack) (resolve_inline path rel) with
              | Error e -> Error e
              | Ok t -> children (t :: acc) rest)
        in
        (match children [] (file_inline_paths file_ast) with
        | Error e -> Error e
        | Ok children ->
            Ok { path; name = project_name file_ast; children })

let rec tree_paths tree =
  tree.path :: List.concat_map tree_paths tree.children

let rec format_tree ?(indent = 0) tree =
  let label =
    let base = Filename.basename tree.path in
    match tree.name with Some n -> Printf.sprintf "%s (%s)" base n | None -> base
  in
  let line = String.make indent ' ' ^ label in
  line :: List.concat_map (format_tree ~indent:(indent + 2)) tree.children

let orphans dir =
  let files = Util.find_borg_files dir in
  let referenced = referenced_paths dir in
  List.filter
    (fun path ->
      not (List.mem (norm path) referenced)
      &&
      match parse_file path with
      | file_ast -> (not (has_inlines file_ast)) && not (has_no_inline file_ast)
      | exception _ -> false)
    files
