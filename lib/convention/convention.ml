(** Convention dispatch: what a language's project looks like.

    Provides the built-in conventions (ocaml-dune, go-modules, rust-cargo)
    and the declaration seam ((convention NAME) in the root spec).
    Adapters consume the same declaration (docs/adapters.borg,
    other-languages). *)

type t = {
  name : string;
  component_ext : string list;
  interface_ext : string option;
  excluded_dirs : string list;
  conventional_files : string list;
}

let ocaml_dune =
  {
    name = "ocaml-dune";
    component_ext = [ ".ml" ];
    interface_ext = Some ".mli";
    excluded_dirs = [ "_build"; ".git" ];
    conventional_files =
      [ "README"; "README.md"; "LICENSE"; "LICENSE.md"; "AGENTS.md";
        "TODO.md"; "CHANGELOG.md"; "dune-project"; "dune" ];
  }

let go_modules =
  {
    name = "go-modules";
    component_ext = [ ".go" ];
    interface_ext = None;
    excluded_dirs = [ "vendor"; ".git" ];
    conventional_files =
      [ "README"; "README.md"; "LICENSE"; "LICENSE.md"; "AGENTS.md";
        "TODO.md"; "CHANGELOG.md"; "go.mod"; "go.sum" ];
  }

let rust_cargo =
  {
    name = "rust-cargo";
    component_ext = [ ".rs" ];
    interface_ext = None;
    excluded_dirs = [ "target"; ".git" ];
    conventional_files =
      [ "README"; "README.md"; "LICENSE"; "LICENSE.md"; "AGENTS.md";
        "TODO.md"; "CHANGELOG.md"; "Cargo.toml"; "Cargo.lock" ];
  }

let default = ocaml_dune

let all = [ ocaml_dune; go_modules; rust_cargo ]

let of_string s = List.find_opt (fun c -> c.name = s) all

(** Read (convention NAME) from a root .borg file's project form. *)
let resolve_from_file path =
  try
    let file = Borge_lang.Parse.parse_file (Util.read_file path) in
    let rec find = function
      | [] -> default
      | (swc : Borge_lang.Ast.sexp_with_comments) :: rest -> (
          match swc.node with
          | Borge_lang.Ast.List (_, children) -> (
              match
                List.find_map
                  (fun c ->
                    match c with
                    | Borge_lang.Ast.List
                        (_, Borge_lang.Ast.Atom (_, "convention")
                         :: Borge_lang.Ast.Atom (_, name) :: _) ->
                        Some name
                    | _ -> None)
                  children
              with
              | Some name -> ( match of_string name with Some c -> c | None -> default)
              | None -> find rest)
          | _ -> find rest)
    in
    find file.top_level
  with _ -> default

let resolve dir =
  match Borge_project.Project.find_roots dir with
  | [] -> default
  | root :: _ -> resolve_from_file root

let is_component conv path =
  List.exists (fun ext -> Filename.check_suffix path ext) conv.component_ext

let is_interface conv path =
  match conv.interface_ext with
  | None -> false
  | Some ext -> Filename.check_suffix path ext

let is_excluded_dir conv name = List.mem name conv.excluded_dirs
