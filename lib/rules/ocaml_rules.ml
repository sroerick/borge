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

(** Exported-but-undefined and defined-but-unexported, for sections that
    declare (exports ...). Vacuous when no section declares exports. *)
let path_parts p =
  String.split_on_char '/' p
  |> List.filter (fun c -> c <> "" && c <> ".")

(* How many leading path components two paths share. *)
let common_prefix_steps a b =
  let rec go n xs ys =
    match (xs, ys) with
    | x :: xs, y :: ys when x = y -> go (n + 1) xs ys
    | _ -> n
  in
  go 0 (path_parts a) (path_parts b)

let surface_drift ctx =
  (* Two projects in one tree can each hold a module with the same name
     (borge/lib/lang/ast.ml and pp/lisp/lib/ast.ml are an example). A
     section describes the definition file nearest it, so only candidates
     sharing the longest leading path with the spec count; when the spec
     shares no path with any candidate, all candidates count, as before. *)
  let defined_for spec_path name =
    let candidates =
      ctx.facts
      |> List.filter (fun (f : Facts.fact) ->
             (f.kind = "value-binding" || f.kind = "type-decl"
             || f.kind = "exception-decl")
             && norm (Filename.remove_extension (Filename.basename f.path)) = name)
    in
    let spec_dir = Filename.dirname spec_path in
    let best =
      List.fold_left
        (fun acc (f : Facts.fact) -> max acc (common_prefix_steps spec_dir f.path))
        0 candidates
    in
    candidates
    |> List.filter (fun (f : Facts.fact) ->
           best = 0 || common_prefix_steps spec_dir f.path = best)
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
             let defined = defined_for name in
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
