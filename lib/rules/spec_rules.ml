(** Spec rules: what the spec tree declares about itself (docs/rules.borg,
    spec-rules). These read only spec facts and the file tree. *)

open Borge_facts
open Rules

let known_status =
  [ "planned"; "in-progress"; "partial"; "implemented"; "verified";
    "needs-review"; "deprecated" ]

let payload_status (f : Facts.fact) =
  List.find_map
    (fun p ->
      match p with
      | Borge_lang.Ast.List
          (_, Borge_lang.Ast.Atom (_, "status") :: Borge_lang.Ast.Atom (_, s) :: _)
        ->
          Some s
      | _ -> None)
    f.payload

let section_name (f : Facts.fact) =
  List.find_map
    (fun p ->
      match p with
      | Borge_lang.Ast.Atom (_, s) -> Some s
      | Borge_lang.Ast.String (_, sv) ->
          Some
            (match sv with
            | Borge_lang.Ast.Quoted q -> q.q_content
            | Borge_lang.Ast.Verbatim v -> v.v_content)
      | _ -> None)
    f.payload

let is_section (f : Facts.fact) = f.kind = "section" || f.kind = "subsection"

(** A file's project status: the first status-value before its first
    section. pp-borge's work index reads the same rule (project_work.py,
    fact_root_status), and a top-level section without its own status
    inherits it there; lint agrees so the two never disagree. *)
let project_status ctx path =
  let in_file kind (f : Facts.fact) = f.path = path && f.kind = kind in
  let first_section =
    List.fold_left
      (fun acc (f : Facts.fact) ->
        if f.path = path && is_section f then min acc f.pos.line else acc)
      max_int ctx.facts
  in
  ctx.facts
  |> List.filter (in_file "status-value")
  |> List.filter (fun (f : Facts.fact) -> f.pos.line < first_section)
  |> List.sort (fun (a : Facts.fact) b -> compare a.pos.line b.pos.line)
  |> List.find_map (fun (f : Facts.fact) ->
         match f.payload with Borge_lang.Ast.Atom (_, v) :: _ -> Some v | _ -> None)

(** Every section carries a status from the known vocabulary, its own or,
    for a top-level section, its project's. *)
let orphan_section ctx =
  ctx.facts
  |> List.filter is_section
  |> List.concat_map (fun f ->
         let name = match section_name f with Some n -> n | None -> "?" in
         let inherited =
           if f.kind = "section" then project_status ctx f.path else None
         in
         match
           (match payload_status f with Some s -> Some s | None -> inherited)
         with
         | None ->
             [ issue ~pos:f.pos ~rule:"orphan-section" ~severity:Error
                 ~path:f.path
                 (Printf.sprintf "section %s has no status" name) ]
         | Some s when not (List.mem s known_status) ->
             [ issue ~pos:f.pos ~rule:"orphan-section" ~severity:Error
                 ~path:f.path
                 (Printf.sprintf "section %s has unknown status %s" name s) ]
         | Some _ -> [])

(** Flat execution metadata emitted by Spec_facts. These readers deliberately
    know only declaration facts, never requirement prose or execution state. *)
let payload_values key (f : Facts.fact) =
  List.filter_map
    (fun p ->
      match p with
      | Borge_lang.Ast.List (_, Borge_lang.Ast.Atom (_, k) :: [ value ])
        when k = key ->
          (match value with
          | Borge_lang.Ast.Atom (_, v) -> Some v
          | Borge_lang.Ast.String (_, sv) ->
              (match sv with
              | Borge_lang.Ast.Quoted q -> Some q.q_content
              | Borge_lang.Ast.Verbatim v -> Some v.v_content)
          | _ -> None)
      | _ -> None)
    f.payload

let node_path f = payload_values "path-segment" f

let execution_contract ctx =
  let sections = List.filter is_section ctx.facts in
  List.concat_map
    (fun (f : Facts.fact) ->
      let declarations = payload_values "execution-declared" f in
      if List.for_all (( = ) "false") declarations then []
      else
        let path = node_path f in
        let display = String.concat "/" path in
        let errors = ref [] in
        let add message =
          errors :=
            issue ~pos:f.pos ~rule:"execution-contract" ~severity:Error
              ~path:f.path message
            :: !errors
        in
        if path = [] then add "executable node has no canonical node path";
        if List.length declarations <> 1 then
          add
            (Printf.sprintf "executable node %s has %d execution declarations, want 1"
               display (List.length declarations));
        if
          List.exists
            (fun (other : Facts.fact) ->
              if other.path <> f.path then false
              else
                let other_path = node_path other in
                List.length other_path > List.length path
                &&
                let rec prefix xs ys =
                  match (xs, ys) with
                  | [], _ -> true
                  | x :: xs, y :: ys when x = y -> prefix xs ys
                  | _ -> false
                in
                prefix path other_path)
            sections
        then add (Printf.sprintf "executable node %s is not a leaf" display);
        let scopes = payload_values "execution-scope" f in
        if List.length scopes <> 1 || List.hd scopes = "" then
          add
            (Printf.sprintf "executable node %s must declare exactly one nonempty scope"
               display);
        let kinds = payload_values "execution-kind" f in
        if List.length kinds <> 1 || not (List.mem (List.hd kinds) [ "code"; "test" ]) then
          add
            (Printf.sprintf "executable node %s must declare kind code or test"
               display);
        if payload_values "verification-declared" f <> [ "true" ] then
          add
            (Printf.sprintf "executable node %s has no verification of its own"
               display);
        let dependencies = payload_values "depends" f in
        if List.length (List.sort_uniq String.compare dependencies)
           <> List.length dependencies
        then add (Printf.sprintf "executable node %s has duplicate dependencies" display);
        List.rev !errors)
    sections

(** Every .borg file is either inlined from a parent or declares
    (no-inline); exactly one root per tree; inline cycles and missing
    children are structural errors. This check is pre-store by design:
    it is about the file tree, not about facts (docs/rules.borg). *)
let inline_tree_integrity ctx =
  let roots = Borge_project.Project.find_roots ctx.root in
  let issues = ref [] in
  let add path msg =
    issues :=
      issue ~rule:"inline-tree-integrity" ~severity:Error ~path msg :: !issues
  in
  if roots = [] then add ctx.root "no root .borg file found";
  List.iter
    (fun root ->
      match Borge_project.Project.build_tree root with
      | Ok _ -> ()
      | Error (Borge_project.Project.File_not_found p) ->
          add root (Printf.sprintf "inlined file not found: %s" p)
      | Error (Borge_project.Project.Parse_error (p, msg)) ->
          add root (Printf.sprintf "parse error in %s: %s" p msg)
      | Error (Borge_project.Project.Cycle_detected path) ->
          add root
            (Printf.sprintf "inline cycle: %s" (String.concat " -> " path)))
    roots;
  List.iter
    (fun p ->
      add p "orphan .borg file: no parent inlines it and it does not declare (no-inline)")
    (Borge_project.Project.orphans ctx.root);
  List.rev !issues


(** --- comment-integrity ------------------------------------------- *)

(** Authorship counts as human unless every listed author is agent/bot. *)
let is_human_authorship = function
  | Borge_lang.Ast.Single a -> a <> "agent" && a <> "bot"
  | Borge_lang.Ast.Multiple xs ->
      List.exists (fun a -> a <> "agent" && a <> "bot") xs

let human_comments_of_src src =
  let file = Borge_lang.Parse.parse_file src in
  let acc = ref [] in
  Borge_lang.Ast.iter_comments file (fun c ->
      match c with
      | Borge_lang.Ast.Annotated ac when is_human_authorship ac.Borge_lang.Ast.authorship ->
          let text =
            match ac.Borge_lang.Ast.value with
            | Some (Borge_lang.Ast.Quoted q) -> q.q_content
            | Some (Borge_lang.Ast.Verbatim v) -> v.v_content
            | None -> ""
          in
          acc := (ac.Borge_lang.Ast.start_line, text) :: !acc
      | _ -> ());
  List.rev !acc

(** Human comments present in [baseline] but absent from [current], as
    (baseline line, text). This is the deleted-human-comment rule from
    1.0; it is the only rule allowed to read git history. *)
let deleted_human_comments ~baseline ~current =
  let baseline_comments = human_comments_of_src baseline in
  let current_texts = List.map snd (human_comments_of_src current) in
  List.filter (fun (_, text) -> not (List.mem text current_texts)) baseline_comments

let strip_dot p =
  let n = String.length p in
  if n >= 2 && String.sub p 0 2 = "./" then String.sub p 2 (n - 2) else p

let relative_path ~root path =
  let p = strip_dot path in
  let root = strip_dot root in
  if root = "." || root = "" then p
  else
    let prefix = root ^ "/" in
    if String.length p > String.length prefix
       && String.sub p 0 (String.length prefix) = prefix
    then String.sub p (String.length prefix) (String.length p - String.length prefix)
    else p

let git_show ~root rel =
  let cmd =
    Printf.sprintf "git -C %s show HEAD:%s 2>/dev/null" (Filename.quote root)
      (Filename.quote rel)
  in
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 8192 in
  let chunk = Bytes.create 4096 in
  (try
     let rec loop () =
       let n = input ic chunk 0 4096 in
       if n > 0 then begin
         Buffer.add_subbytes buf chunk 0 n;
         loop ()
       end
     in
     loop ()
   with End_of_file -> ());
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> Some (Buffer.contents buf)
  | _ -> None

let comment_integrity ctx =
  if not (Sys.file_exists (Filename.concat ctx.root ".git")) then []
  else
    ctx.borg_files
    |> List.concat_map (fun path ->
           let rel = relative_path ~root:ctx.root path in
           match git_show ~root:ctx.root rel with
           | None -> []
           | Some baseline -> (
               match
                 deleted_human_comments ~baseline ~current:(Util.read_file path)
               with
               | exception _ -> []
               | deleted ->
                   List.map
                     (fun (line, text) ->
                       let excerpt =
                         if String.length text > 40 then
                           String.sub text 0 40 ^ "..."
                         else text
                       in
                       issue
                         ~pos:{ Borge_lang.Ast.line; col = 0; offset = 0 }
                         ~rule:"comment-integrity" ~severity:Error ~path
                         (Printf.sprintf
                            "human comment removed since HEAD: %s" excerpt))
                     deleted))

(** --- project-has-readme ------------------------------------------ *)

let readme_candidates = [ "README.md"; "README"; "README.org"; "README.txt" ]

let project_has_readme ctx =
  if ctx.borg_files = [] then []
  else
    let existing =
      List.find_opt
        (fun name ->
          let full = Filename.concat ctx.root name in
          Sys.file_exists full && not (Sys.is_directory full))
        readme_candidates
    in
    match existing with
    | None ->
        [ issue ~rule:"project-has-readme" ~severity:Warning ~path:ctx.root
            "project directory has no README.md" ]
    | Some name ->
        let full = Filename.concat ctx.root name in
        let content =
          try String.trim (Util.read_file full) with _ -> ""
        in
        if content = "" then
          [ issue ~rule:"project-has-readme" ~severity:Warning ~path:full
              (Printf.sprintf "%s is empty" name) ]
        else []

let spec_rules : Rules.rule list =
  [
    {
      id = "orphan-section";
      severity = Error;
      depth = P0;
      run = orphan_section;
    };
    {
      id = "execution-contract";
      severity = Error;
      depth = P0;
      run = execution_contract;
    };
    {
      id = "inline-tree-integrity";
      severity = Error;
      depth = P0;
      run = inline_tree_integrity;
    };
    {
      id = "comment-integrity";
      severity = Error;
      depth = P0;
      run = comment_integrity;
    };
    {
      id = "project-has-readme";
      severity = Warning;
      depth = P0;
      run = project_has_readme;
    };
  ]
