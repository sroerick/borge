(** The default OCaml rule pack (docs/rules.borg, ocaml-rules).

    All p0: no rule here needs typedtree facts. *)

open Borge_facts
open Rules

let norm s =
  String.lowercase_ascii s
  |> String.map (function '-' -> '_' | c -> c)

let atom_of = function
  | Borge_lang.Ast.Atom (_, s) -> Some s
  | Borge_lang.Ast.String (_, sv) ->
      Some
        (match sv with
        | Borge_lang.Ast.Quoted q -> q.q_content
        | Borge_lang.Ast.Verbatim v -> v.v_content)
  | _ -> None

let section_names ctx =
  ctx.facts
  |> List.filter (fun (f : Facts.fact) ->
         f.kind = "section" || f.kind = "subsection" || f.kind = "project")
  |> List.filter_map (fun (f : Facts.fact) ->
         List.find_map
           (fun p ->
             match p with
             | Borge_lang.Ast.Atom (_, s) -> Some (norm s)
             | _ -> None)
           f.payload)

let module_list_of (f : Facts.fact) =
  List.find_map
    (fun p ->
      match p with
      | Borge_lang.Ast.List
          (_, Borge_lang.Ast.Atom (_, "modules") :: rest) ->
          let items =
            match rest with
            | [ Borge_lang.Ast.List (_, items) ] -> items
            | items -> items
          in
          Some (List.filter_map atom_of items)
      | _ -> None)
    f.payload

let stanzas ctx =
  List.filter (fun (f : Facts.fact) -> f.kind = "stanza") ctx.facts

(** Every module bound by an explicit dune (modules ...) list has a spec
    section naming it. Spec sections naming no module surface in the
    other direction only when they claim to describe a module; this
    rule reports the first direction. *)
let module_has_spec ctx =
  let names = section_names ctx in
  stanzas ctx
  |> List.concat_map (fun (f : Facts.fact) ->
         match module_list_of f with
         | None | Some [] -> []
         | Some modules ->
             modules
             |> List.filter (fun m -> not (List.mem (norm m) names))
             |> List.map (fun m ->
                    issue ~pos:f.pos ~rule:"module-has-spec"
                      ~severity:Warning ~path:f.path
                      (Printf.sprintf
                         "module %s is built by dune but no section names it" m)))

type dune_entry = { modules : string list option; include_subdirs : bool }

(** .ml/.mli files claimed by no dune stanza. Ownership follows dune:
    a stanza claims its own directory; with (include_subdirs unqualified)
    or (include_subdirs lax) it also claims descendant directories that
    hold no dune file of their own. A stanza without an explicit
    (modules ...) claims every source file in that scope. *)
let orphan_source ctx =
  let dirs = Hashtbl.create 16 in
  let entry dir =
    match Hashtbl.find_opt dirs dir with
    | Some e -> e
    | None -> { modules = None; include_subdirs = false }
  in
  List.iter
    (fun (f : Facts.fact) ->
      if f.kind = "stanza" then
        let dir = Filename.dirname f.path in
        match f.payload with
        | Borge_lang.Ast.Atom (_, "include-subdirs") :: _ ->
            let include_subdirs =
              match
                List.find_map
                  (fun p ->
                    match p with
                    | Borge_lang.Ast.List
                        (_, Borge_lang.Ast.Atom (_, "mode")
                         :: Borge_lang.Ast.Atom (_, m) :: _) ->
                        Some m
                    | _ -> None)
                  f.payload
              with
              | Some ("unqualified" | "lax") -> true
              | _ -> false
            in
            Hashtbl.replace dirs dir
              { (entry dir) with include_subdirs }
        | _ -> (
            match module_list_of f with
            | Some ms ->
                Hashtbl.replace dirs dir { (entry dir) with modules = Some ms }
            | None -> Hashtbl.replace dirs dir (entry dir)))
    ctx.facts;
  let rec nearest dir =
    if Hashtbl.mem dirs dir then Some dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then None else nearest parent
  in
  let claimed path =
    let dir = Filename.dirname path in
    let module_name =
      Filename.remove_extension (Filename.basename path) |> String.capitalize_ascii
    in
    match nearest dir with
    | None -> false
    | Some owner ->
        let e = Hashtbl.find dirs owner in
        let in_scope = owner = dir || e.include_subdirs in
        in_scope
        &&
        match e.modules with
        | None -> true
        | Some modules -> List.mem (norm module_name) (List.map norm modules)
  in
  ctx.ocaml_files
  |> List.filter (fun p -> not (claimed p))
  |> List.map (fun p ->
         issue ~rule:"orphan-source" ~severity:Warning ~path:p
           "source file is not claimed by any dune stanza")

(** The dune project a file belongs to: the nearest ancestor directory
    (relative to the scan root) that holds a dune-project file. Two
    modules can share a basename across projects — borge/lib/lang/ast.ml
    and pp/lisp/lib/ast.ml both answer to "ast" — and only the one in the
    spec file's own project is that section's subject. *)
let project_root ctx path =
  (* [path] can be absolute while [ctx.root] is not (a scan rooted at an
     absolute path hands every fact an absolute path). Strip the scan root
     first, so the walk names real components instead of concatenating a
     root onto an already-rooted path. Without this the walk finds no
     dune-project above either the spec or the source, both sides answer
     None, and scoping silently switches off across the whole tree. *)
  let strip_root path =
    let root =
      if Filename.check_suffix ctx.root "/" then ctx.root else ctx.root ^ "/"
    in
    let n = String.length root in
    if String.length path >= n && String.sub path 0 n = root then
      String.sub path n (String.length path - n)
    else path
  in
  let rel = strip_root path in
  let rec up dir =
    let full =
      if Filename.is_relative rel then
        match dir with
        | "" | "." -> ctx.root
        | d -> Filename.concat ctx.root d
      else dir
    in
    if Sys.file_exists (Filename.concat full "dune-project") then Some full
    else
      match dir with
      | "" | "." | "/" -> None
      | d ->
          let parent = Filename.dirname d in
          if parent = d then None else up parent
  in
  up (Filename.dirname rel)

(** Same dune project, or unknown on either side (then don't scope). *)
let same_project ctx spec_path module_path =
  match (project_root ctx spec_path, project_root ctx module_path) with
  | Some a, Some b -> a = b
  | _ -> true

(** Exported-but-undefined and defined-but-unexported, for sections that
    declare (exports ...). Vacuous when no section declares exports. *)
let surface_drift ctx =
  let defined_for ~from name =
    ctx.facts
    |> List.filter (fun (f : Facts.fact) ->
           (f.kind = "value-binding" || f.kind = "type-decl"
           || f.kind = "exception-decl")
           && norm (Filename.remove_extension (Filename.basename f.path)) = name
           && same_project ctx from f.path)
    |> List.filter_map (fun (f : Facts.fact) ->
           List.find_map
             (fun p ->
               match p with
               | Borge_lang.Ast.Atom (_, s) -> Some s
               | _ -> None)
             f.payload)
  in
  ctx.facts
  |> List.filter (fun (f : Facts.fact) -> f.kind = "exports")
  |> List.concat_map (fun (f : Facts.fact) ->
         match f.payload with
         | Borge_lang.Ast.Atom (_, name) :: Borge_lang.Ast.List (_, items) :: _ ->
             let name = norm name in
             let exports = List.filter_map atom_of items in
             let defined = defined_for ~from:f.path name in
             if defined = [] then []
             else
               let missing =
                 exports
                 |> List.filter (fun e -> not (List.mem e defined))
                 |> List.map (fun e ->
                        issue ~pos:f.pos ~rule:"surface-drift"
                          ~severity:Error ~path:f.path
                          (Printf.sprintf
                             "%s exports %s but no such definition exists" name e))
               in
               let extra =
                 defined
                 |> List.filter (fun d -> not (List.mem d exports))
                 |> List.map (fun d ->
                        issue ~pos:f.pos ~rule:"surface-drift"
                          ~severity:Error ~path:f.path
                          (Printf.sprintf
                             "%s defines %s but the spec does not export it"
                             name d))
               in
               missing @ extra
         | _ -> [])

(** Interface-level values and types with no doc comment in the two
    lines above them. *)
let export_has_doc ctx =
  let comments =
    ctx.facts
    |> List.filter (fun (f : Facts.fact) -> f.kind = "comment")
    |> List.map (fun (f : Facts.fact) -> (f.path, f.pos.Borge_lang.Ast.line))
  in
  ctx.facts
  |> List.filter (fun (f : Facts.fact) ->
         Filename.check_suffix f.path ".mli"
         && (f.kind = "value-binding" || f.kind = "type-decl"))
  |> List.filter (fun (f : Facts.fact) ->
         not
           (List.exists
              (fun (p, l) ->
                p = f.path
                && l < f.pos.Borge_lang.Ast.line
                && f.pos.Borge_lang.Ast.line - l <= 2)
              comments))
  |> List.map (fun (f : Facts.fact) ->
         let name =
           match List.find_map atom_of f.payload with Some n -> n | None -> "?"
         in
         issue ~pos:f.pos ~rule:"export-has-doc" ~severity:Warning ~path:f.path
           (Printf.sprintf "%s in the interface has no doc comment" name))

let ocaml_rules : Rules.rule list =
  [
    { id = "module-has-spec"; severity = Warning; depth = P0; run = module_has_spec };
    { id = "orphan-source"; severity = Warning; depth = P0; run = orphan_source };
    { id = "surface-drift"; severity = Error; depth = P0; run = surface_drift };
    { id = "export-has-doc"; severity = Warning; depth = P0; run = export_has_doc };
  ]

(** The two drift classes the CLI can select with --modules/--docs:
    module surface (what dune builds versus what the spec names) and
    documentation (what the interface owes its reader). *)
let module_rules = [ "module-has-spec"; "orphan-source"; "surface-drift" ]
let doc_rules = [ "export-has-doc" ]

(** [--modules] alone selects the module class, [--docs] alone the doc
    class; neither or both select the whole pack, so a filter can never
    hide a rule from a run that asked for every rule. *)
let select_drift ~modules ~docs rules =
  if modules = docs then rules
  else
    let ids = if modules then module_rules else doc_rules in
    List.filter (fun (r : Rules.rule) -> List.mem r.id ids) rules
