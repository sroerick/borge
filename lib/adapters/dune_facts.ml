(** Dune adapter: stanza facts from dune files, using borge's own parser.

    Dune files are s-expressions, so no separate parser is needed
    (docs/adapters.borg, dune-adapter). Read-only. *)

open Borge_facts

let sv_content = function
  | Borge_lang.Ast.Quoted q -> q.q_content
  | Borge_lang.Ast.Verbatim v -> v.v_content

let atom_of = function
  | Borge_lang.Ast.Atom (_, s) -> Some s
  | Borge_lang.Ast.String (_, sv) -> Some (sv_content sv)
  | _ -> None

let name_of children =
  List.find_map
    (fun c ->
      match c with
      | Borge_lang.Ast.List (_, h :: items) when atom_of h = Some "name" ->
          (match items with x :: _ -> atom_of x | [] -> None)
      | _ -> None)
    children

let atoms_of key children =
  List.concat_map
    (fun c ->
      match c with
      | Borge_lang.Ast.List (_, h :: items) when atom_of h = Some key ->
          List.filter_map atom_of items
      | _ -> [])
    children

let kind_of = function
  | "library" -> Some "library"
  | "executable" | "executables" -> Some "executables"
  | "test" | "tests" -> Some "test"
  | _ -> None

let a = Facts.atom
let l = Facts.list

let stanza_fact ~path (node : Borge_lang.Ast.sexp) =
  match node with
  | Borge_lang.Ast.List (pos, head :: children) -> (
      match atom_of head with
      | Some "include_subdirs" ->
          let mode =
            match children with
            | x :: _ -> (match atom_of x with Some m -> m | None -> "no")
            | [] -> "no"
          in
          Some
            (Facts.make ~kind:"stanza" ~path ~pos
               ~payload:[ a pos "include-subdirs"; l pos [ a pos "mode"; a pos mode ] ])
      | Some kw -> (
          match kind_of kw with
          | None -> None
          | Some kind ->
              let name =
                match name_of children with
                | Some n -> [ l pos [ a pos "name"; a pos n ] ]
                | None -> []
              in
              let has_child key =
                List.exists
                  (fun c ->
                    match c with
                    | Borge_lang.Ast.List (_, h :: _) -> atom_of h = Some key
                    | _ -> false)
                  children
              in
              let modules =
                if has_child "modules" then
                  [ l pos
                      [ a pos "modules";
                        l pos (List.map (a pos) (atoms_of "modules" children)) ] ]
                else []
              in
              let libraries =
                [ l pos
                    [ a pos "libraries";
                      l pos (List.map (a pos) (atoms_of "libraries" children)) ] ]
              in
              Some
                (Facts.make ~kind:"stanza" ~path ~pos
                   ~payload:([ a pos kind ] @ name @ modules @ libraries)))
      | None -> None)
  | _ -> None

let of_string ~path src =
  let file = Borge_lang.Parse.parse_file src in
  List.filter_map
    (fun (swc : Borge_lang.Ast.sexp_with_comments) ->
      stanza_fact ~path swc.node)
    file.top_level

let of_file path = of_string ~path (Util.read_file path)

(** The adapter descriptor (docs/adapters.borg, contract): dune files
    under the ocaml-dune convention, extractor, declared p0 depth. *)
let adapter : Adapter.t =
  {
    name = "dune";
    depth = Adapter.Parse;
    belongs =
      (fun ~convention ~path ->
        convention = "ocaml-dune" && Filename.basename path = "dune");
    extract = (fun ~path src -> of_string ~path src);
  }

(** All dune facts under [dir], files in sorted path order. A file that
    cannot be read or parsed degrades to zero facts plus an advisory. *)
let collect dir =
  Util.find_dune_files dir |> List.concat_map (Adapter.run_file adapter)
