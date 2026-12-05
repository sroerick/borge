(** borge 2 CLI. Stage 1: language plumbing.

    Commands that only need the spec language: balance, parse, fmt, print,
    nodes, normalize, inline, version. Analysis commands arrive in later
    stages (docs/cli.borg). *)

open Cmdliner

let version = Borge_version.Version.v

(* ------------------------------------------------------------------ *)
(* helpers                                                             *)
(* ------------------------------------------------------------------ *)

let print_parse_error path (e : Borge_lang.Error.parse_error) =
  Printf.eprintf "%s:%d:%d: %s\n" path e.line e.column e.message

let read_file = Util.read_file

(* ------------------------------------------------------------------ *)
(* balance                                                             *)
(* ------------------------------------------------------------------ *)

let run_balance file verbose json =
  match Borge_lang.Balance.check (read_file file) with
  | Borge_lang.Balance.Balanced { max_depth } ->
      if json then
        print_endline
          (Borge_json_out.Json_out.to_string
             (Borge_json_out.Json_out.balance_ok ~max_depth))
      else Printf.printf "balanced: %s (max nesting depth %d)\n" file max_depth;
      exit 0
  | Borge_lang.Balance.Imbalanced errors ->
      if json then
        print_endline
          (Borge_json_out.Json_out.to_string
             (Borge_json_out.Json_out.balance_errors
                (List.map Borge_lang.Balance.string_of_error errors)))
      else
        List.iter
          (fun detail ->
            Printf.eprintf "%s\n" (Borge_lang.Balance.string_of_error detail);
            match detail with
            | Borge_lang.Balance.Unclosed_parens frames when verbose ->
                print_string (Borge_lang.Balance.string_of_paren_stack frames)
            | _ -> ())
          errors;
      exit 1

let balance_file =
  Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE"
         ~doc:"The .borg file to check")

let balance_verbose =
  Arg.(value & flag & info ["verbose"; "v"]
         ~doc:"On unclosed parens, show the full paren stack")

let json_out =
  Arg.(value & flag & info ["json"] ~doc:"Emit machine-readable JSON")

let balance_cmd =
  let run file verbose json = run_balance file verbose json in
  let doc = "check structural balance of a .borg file" in
  Cmd.v (Cmd.info "balance" ~doc)
    Term.(const run $ balance_file $ balance_verbose $ json_out)

(* ------------------------------------------------------------------ *)
(* parse                                                               *)
(* ------------------------------------------------------------------ *)

let status_counts file_ast =
  let counts = Hashtbl.create 8 in
  Borge_lang.Ast.fold_sexps file_ast ()
    (fun () sexp ->
      match sexp with
      | Borge_lang.Ast.List (_, Borge_lang.Ast.Atom (_, "status")
                               :: Borge_lang.Ast.Atom (_, s) :: _) ->
          Hashtbl.replace counts s (1 + match Hashtbl.find_opt counts s with Some n -> n | None -> 0)
      | _ -> ());
  counts

let run_parse file quiet json =
  match Borge_lang.Parse.parse_file (read_file file) with
  | exception Borge_lang.Error.Parse_error e ->
      if json then
        print_endline
          (Borge_json_out.Json_out.to_string
             (Borge_json_out.Json_out.parse_error ~path:file ~line:e.line
                ~col:e.column ~message:e.message))
      else print_parse_error file e;
      exit 1
  | file_ast ->
        let sections = Borge_project.Project.count_sections file_ast in
      let counts = status_counts file_ast in
      let statuses =
        List.filter_map
          (fun s ->
            match Hashtbl.find_opt counts s with
            | Some n when n > 0 -> Some (s, n)
            | _ -> None)
              [ "planned"; "in-progress"; "partial"; "implemented"; "verified"; "needs-review"; "drifted"; "deprecated"; "blank" ]
      in
      if json then
        print_endline
          (Borge_json_out.Json_out.to_string
             (Borge_json_out.Json_out.parse_ok
                ~project:(Borge_project.Project.project_name file_ast)
                  ~sections ~statuses))
      else if not quiet then begin
        Printf.printf "Valid .borg file: %s\n" file;
        (match Borge_project.Project.project_name file_ast with
        | Some n -> Printf.printf "  Project: %s\n" n
        | None -> ());
          Printf.printf "  Sections: %d\n" sections;
        List.iter (fun (s, n) -> Printf.printf "  %s: %d\n" s n) statuses
      end;
      exit 0

let parse_file_arg =
  Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE"
         ~doc:"The .borg file to parse")

let quiet =
  Arg.(value & flag & info ["quiet"; "q"] ~doc:"Suppress all output except errors")

let parse_cmd =
  let run file quiet json = run_parse file quiet json in
  Cmd.v (Cmd.info "parse" ~doc:"parse a .borg file and validate its structure")
    Term.(const run $ parse_file_arg $ quiet $ json_out)

(* ------------------------------------------------------------------ *)
(* fmt                                                                 *)
(* ------------------------------------------------------------------ *)

let strip_trailing_newlines s =
  let i = ref (String.length s - 1) in
  while !i >= 0 && s.[!i] = '\n' do decr i done;
  String.sub s 0 (!i + 1)

let show_diff original formatted =
  let orig = String.split_on_char '\n' original in
  let fmt = String.split_on_char '\n' formatted in
  Printf.printf "--- original\n+++ formatted\n";
  let rec go n o f =
    match (o, f) with
    | [], [] -> ()
    | x :: xs, [] -> Printf.printf "-%3d | %s\n" n x; go (n + 1) xs []
    | [], y :: ys -> Printf.printf "+%3d | %s\n" n y; go (n + 1) [] ys
    | x :: xs, y :: ys ->
        if x = y then Printf.printf " %3d | %s\n" n x
        else begin
          Printf.printf "-%3d | %s\n" n x;
          Printf.printf "+%3d | %s\n" n y
        end;
        go (n + 1) xs ys
  in
  go 1 orig fmt

let format_string_or_repair input repair =
  try Borge_lang.Print.print_file (Borge_lang.Parse.parse_file input)
  with Borge_lang.Error.Parse_error _ as exn ->
    if repair then
      Borge_lang.Print.print_file
        (Borge_lang.Parse.parse_file (Borge_lang.Balance.repair input))
    else raise exn

let run_fmt file check diff output quiet repair =
  let input = read_file file in
  match
    try Ok (format_string_or_repair input repair)
    with Borge_lang.Error.Parse_error e ->
      print_parse_error file e;
      exit 1
  with
  | Error () -> exit 1
  | Ok formatted ->
      let dirty =
        strip_trailing_newlines input <> strip_trailing_newlines formatted
      in
      if check then begin
        if not quiet then
          Printf.printf "%s: %s\n" (Filename.basename file)
            (if dirty then "needs formatting" else "already formatted");
        exit (if dirty then 1 else 0)
      end
      else if diff then begin
        if not quiet then show_diff input formatted;
        exit (if dirty then 1 else 0)
      end
      else begin
        match output with
        | Some dst ->
            Util.write_file dst formatted;
            if not quiet then Printf.printf "%s\n" dst
        | None -> if not quiet then print_string formatted;
        exit 0
      end

let fmt_file =
  Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE"
         ~doc:"The .borg file to format")

let fmt_output =
  Arg.(value & opt (some string) None & info [ "o" ] ~docv:"FILE"
         ~doc:"Write output to FILE (default: stdout)")

let fmt_check =
  Arg.(value & flag & info ["check"]
         ~doc:"Exit 1 if formatting would change the file")

let fmt_diff =
  Arg.(value & flag & info ["diff"]
         ~doc:"Show diff between current and formatted output")

let fmt_repair =
  Arg.(value & flag & info ["repair"]
         ~doc:"Repair paren imbalance from indentation before formatting")

let fmt_cmd =
  let run file check diff output quiet repair =
    run_fmt file check diff output quiet repair
  in
  Cmd.v (Cmd.info "fmt" ~doc:"format a .borg file to canonical indentation")
    Term.(const run $ fmt_file $ fmt_check $ fmt_diff $ fmt_output $ quiet $ fmt_repair)

(* ------------------------------------------------------------------ *)
(* print                                                               *)
(* ------------------------------------------------------------------ *)

let run_print path quiet =
  match Borge_lang.Parse.parse_file (read_file path) with
  | file_ast ->
      if not quiet then
        print_string (Borge_lang.Print.print_file file_ast);
      exit 0
  | exception Borge_lang.Error.Parse_error e ->
      print_parse_error path e;
      exit 1

let print_arg =
  Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE"
         ~doc:"The .borg file to print")

let print_cmd =
  let run path quiet = run_print path quiet in
  Cmd.v (Cmd.info "print" ~doc:"parse and re-print a .borg file")
    Term.(const run $ print_arg $ quiet)

(* ------------------------------------------------------------------ *)
(* nodes                                                               *)
(* ------------------------------------------------------------------ *)

let run_nodes file =
  match Borge_lang.Parse.parse_file (read_file file) with
  | file_ast ->
      let nodes =
        List.concat_map
          (fun (swc : Borge_lang.Ast.sexp_with_comments) ->
            Borge_format.Nodes.collect_nodes 0 swc.node)
          file_ast.top_level
      in
      List.iter
        (fun info -> print_endline (Borge_format.Nodes.format_node 0 info))
        nodes;
      exit 0
  | exception Borge_lang.Error.Parse_error e ->
      print_parse_error file e;
      exit 1

let nodes_arg =
  Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE"
         ~doc:"The .borg file to enumerate")

let nodes_cmd =
  Cmd.v (Cmd.info "nodes" ~doc:"enumerate every AST node in a .borg file")
    Term.(const run_nodes $ nodes_arg)

(* ------------------------------------------------------------------ *)
(* normalize                                                           *)
(* ------------------------------------------------------------------ *)

let run_normalize dir quiet =
  let files =
    match Borge_project.Project.find_roots dir with
    | [] -> Util.find_borg_files dir
    | roots ->
        List.concat_map
          (fun root ->
            match Borge_project.Project.build_tree root with
            | Ok tree -> Borge_project.Project.tree_paths tree
            | Error _ -> [ root ])
          roots
  in
  let formatted = ref 0 and unchanged = ref 0 in
  List.iter
    (fun path ->
      let input = read_file path in
      match Borge_lang.Parse.parse_file input with
      | exception Borge_lang.Error.Parse_error e ->
          print_parse_error path e;
          exit 1
      | file_ast ->
          let output = Borge_lang.Print.print_file file_ast in
          if strip_trailing_newlines input <> strip_trailing_newlines output then begin
            Util.write_file path output;
            incr formatted;
            if not quiet then Printf.printf "  formatted: %s\n" path
          end
          else incr unchanged)
    files;
  if not quiet then begin
    Printf.printf "\n%d files formatted, %d unchanged.\n" !formatted !unchanged;
    Printf.printf "Comment deletions are now accepted as intentional.\n"
  end;
  exit 0

let normalize_dir =
  Arg.(value & pos 0 dir "." & info [] ~docv:"DIR"
         ~doc:"Directory containing .borg files")

let normalize_cmd =
  let run dir quiet = run_normalize dir quiet in
  Cmd.v (Cmd.info "normalize" ~doc:"format every .borg file in the tree in place")
    Term.(const run $ normalize_dir $ quiet)

(* ------------------------------------------------------------------ *)
(* inline                                                              *)
(* ------------------------------------------------------------------ *)

let run_inline dir quiet =
  let roots = Borge_project.Project.find_roots dir in
  if roots = [] then begin
    if not quiet then Printf.printf "No root .borg files found in '%s'\n" dir;
    exit 1
  end;
  List.iter
    (fun root ->
      match Borge_project.Project.build_tree root with
      | Error (Borge_project.Project.File_not_found path) ->
          Printf.eprintf "Error: file not found: %s\n" path;
          exit 2
      | Error (Borge_project.Project.Parse_error (path, msg)) ->
          Printf.eprintf "Error: parse error in %s: %s\n" path msg;
          exit 2
      | Error (Borge_project.Project.Cycle_detected path) ->
          Printf.eprintf "Error: inline cycle detected: %s\n"
            (String.concat " -> " path);
          exit 2
      | Ok tree ->
          if not quiet then
            List.iter print_endline (Borge_project.Project.format_tree tree))
    roots;
  let orphans = Borge_project.Project.orphans dir in
  if orphans <> [] && not quiet then begin
    Printf.printf "\nStandalone (no-inline) files:\n";
    List.iter (fun p -> Printf.printf "  %s\n" p) orphans
  end;
  exit 0

let inline_dir =
  Arg.(value & pos 0 dir "." & info [] ~docv:"DIR"
         ~doc:"Directory containing .borg files")

let inline_cmd =
  let run dir quiet = run_inline dir quiet in
  Cmd.v (Cmd.info "inline" ~doc:"show the inline tree for a borge project")
    Term.(const run $ inline_dir $ quiet)

(* ------------------------------------------------------------------ *)
(* version                                                             *)
(* ------------------------------------------------------------------ *)

let run_version () =
  print_endline version;
  Stdlib.exit 0

let version_cmd =
  Cmd.v (Cmd.info "version" ~doc:"print the borge version")
    Term.(const run_version $ const ())

(* ------------------------------------------------------------------ *)
(* facts                                                               *)
(* ------------------------------------------------------------------ *)

let spec_facts dir =
  Util.find_borg_files dir
  |> List.concat_map (fun path ->
         match Borge_lang.Parse.parse_file (Util.read_file path) with
         | file_ast -> Borge_facts.Spec_facts.of_file ~path file_ast
         | exception Borge_lang.Error.Parse_error e ->
             Printf.eprintf "advisory: %s:%d:%d: %s (zero facts for this file)\n"
               path e.line e.column e.message;
             [])

let has_convention facts name =
  List.exists
    (fun (f : Borge_facts.Facts.fact) ->
      f.kind = "convention"
      &&
      match f.payload with
      | [ Borge_lang.Ast.Atom (_, v) ] -> v = name
      | _ -> false)
    facts

let collect_all_facts ~depth dir =
  let spec = spec_facts dir in
  let ocaml =
    if has_convention spec "ocaml-dune" then
      Borge_adapters.Dune_facts.collect dir
      @ Borge_adapters.Ocaml_facts.collect dir
      @ Borge_adapters.Typedtree_facts.collect ~depth dir
    else []
  in
  let go =
    if has_convention spec "go-modules" then
      Borge_adapters.Go_facts.collect ~depth dir
    else []
  in
  let rust =
    if has_convention spec "rust-cargo" then
      Borge_adapters.Rust_facts.collect ~depth dir
    else []
  in
  spec @ ocaml @ go @ rust

let collect_facts dir =
  collect_all_facts ~depth:Borge_adapters.Adapter.Parse dir

let spec_only_kind = function
  | "section" | "subsection" | "status-value" | "convention" | "inline-edge"
  | "exports" ->
      true
  | _ -> false

let run_facts dir kind quiet =
  let facts =
    match kind with
    | Some k when spec_only_kind k -> spec_facts dir
    | _ -> collect_facts dir
  in
  let facts =
    match kind with
    | Some k ->
        List.filter (fun (f : Borge_facts.Facts.fact) -> f.kind = k) facts
    | None -> facts
  in
  if not quiet then
    List.iter (fun f -> print_endline (Borge_facts.Facts.to_string f)) facts;
  exit 0

let facts_dir =
  Arg.(value & pos 0 dir "." & info [] ~docv:"DIR"
         ~doc:"Directory containing .borg files")

let facts_kind =
  Arg.(value & opt (some string) None & info ["kind"] ~docv:"KIND"
         ~doc:"Only emit facts of KIND")

let facts_cmd =
  let run dir kind quiet = run_facts dir kind quiet in
  Cmd.v (Cmd.info "facts" ~doc:"emit the fact stream as borge sexps")
    Term.(const run $ facts_dir $ facts_kind $ quiet)

(* ------------------------------------------------------------------ *)
(* check / drift / lint                                                *)
(* ------------------------------------------------------------------ *)

let adapter_depth = function
  | Borge_rules.Rules.P0 -> Borge_adapters.Adapter.Parse
  | Borge_rules.Rules.P1 -> Borge_adapters.Adapter.Typed

let build_context ?(depth = Borge_adapters.Adapter.Parse) dir =
  let facts = collect_all_facts ~depth dir in
  {
    Borge_rules.Rules.facts;
    borg_files = Util.find_borg_files dir;
    ocaml_files = Util.find_ocaml_files dir;
    root = dir;
  }

let report_issues ~json issues =
  if json then
    print_endline
      (Borge_json_out.Json_out.to_string (Borge_json_out.Json_out.issues issues))
  else begin
    List.iter (fun i -> print_endline (Borge_rules.Rules.format_issue i)) issues;
    let errors =
      List.length
        (List.filter
           (fun (i : Borge_rules.Rules.issue) ->
             i.severity = Borge_rules.Rules.Error)
           issues)
    in
    let warnings = List.length issues - errors in
    if issues <> [] then
      Printf.printf "\n%d issue(s): %d error(s), %d warning(s)\n"
        (List.length issues) errors warnings
  end;
  let errors =
    List.length
      (List.filter
         (fun (i : Borge_rules.Rules.issue) ->
           i.severity = Borge_rules.Rules.Error)
         issues)
  in
  exit (if errors > 0 then 1 else 0)

let run_rule_pack dir only rules quiet json =
  let selected = Borge_rules.Rules.select ?only rules in
  let depth = adapter_depth (Borge_rules.Rules.required_depth selected) in
  let ctx = build_context ~depth dir in
  let issues = Borge_rules.Rules.run selected ctx in
  if quiet && issues = [] then exit 0;
  report_issues ~json issues

let all_rules =
  Borge_rules.Spec_rules.spec_rules @ Borge_rules.Ocaml_rules.ocaml_rules

let reserved_rule_ids =
  "user-rules" :: List.map (fun (r : Borge_rules.Rules.rule) -> r.id) all_rules

let rule_arg =
  Arg.(value & opt (some string) None & info ["rule"] ~docv:"ID"
         ~doc:"Run only the rule with this id")

let check_dir =
  Arg.(value & pos 0 dir "." & info [] ~docv:"DIR"
         ~doc:"Directory to check")

let check_cmd =
  let run dir only quiet json =
    let loaded =
      Borge_rules.User_rules.load_dir ~reserved_ids:reserved_rule_ids dir
    in
    let rules =
      all_rules
      @ Borge_rules.User_rules.to_rules loaded
      @ Borge_rules.User_rules.diagnostics_rule loaded
    in
    run_rule_pack dir only rules quiet json
  in
  Cmd.v (Cmd.info "check" ~doc:"run every applicable rule pack")
    Term.(const run $ check_dir $ rule_arg $ quiet $ json_out)

let drift_modules =
  Arg.(value & flag & info ["modules"]
         ~doc:"Run only module/surface/export drift rules")

let drift_docs =
  Arg.(value & flag & info ["docs"]
         ~doc:"Run only interface documentation drift rules (export-has-doc)")

let drift_cmd =
  let run dir only modules docs quiet json =
    let loaded =
      Borge_rules.User_rules.load_dir ~reserved_ids:reserved_rule_ids dir
    in
    let ocaml =
      Borge_rules.Ocaml_rules.select_drift ~modules ~docs
        Borge_rules.Ocaml_rules.ocaml_rules
    in
    let code_user_rules =
      if modules = docs then
        (loaded.rules
         |> List.filter (fun sr -> not (Borge_rules.User_rules.is_spec_only sr))
         |> List.map (fun (sr : Borge_rules.User_rules.spec_rule) -> sr.rule))
        @ Borge_rules.User_rules.diagnostics_rule loaded
      else []
    in
    let rules = ocaml @ code_user_rules in
    run_rule_pack dir only rules quiet json
  in
  Cmd.v (Cmd.info "drift" ~doc:"spec-versus-code drift (the OCaml rule pack)")
    Term.(const run $ check_dir $ rule_arg $ drift_modules $ drift_docs $ quiet
          $ json_out)

let lint_cmd =
  let run dir only quiet json =
    let loaded =
      Borge_rules.User_rules.load_dir ~reserved_ids:reserved_rule_ids dir
    in
    let spec_user_rules =
      loaded.rules
      |> List.filter Borge_rules.User_rules.is_spec_only
      |> List.map (fun (sr : Borge_rules.User_rules.spec_rule) -> sr.rule)
    in
    let rules =
      Borge_rules.Spec_rules.spec_rules
      @ spec_user_rules
      @ Borge_rules.User_rules.diagnostics_rule loaded
    in
    run_rule_pack dir only rules quiet json
  in
  Cmd.v (Cmd.info "lint" ~doc:"spec-only rules")
    Term.(const run $ check_dir $ rule_arg $ quiet $ json_out)

(* ------------------------------------------------------------------ *)
(* stats / report                                                      *)
(* ------------------------------------------------------------------ *)

let fact_status (f : Borge_facts.Facts.fact) =
  List.find_map
    (fun p ->
      match p with
      | Borge_lang.Ast.List
          (_, Borge_lang.Ast.Atom (_, "status") :: Borge_lang.Ast.Atom (_, s) :: _)
        ->
          Some s
      | _ -> None)
    f.payload

let count_kind facts kind =
  List.length
    (List.filter (fun (f : Borge_facts.Facts.fact) -> f.kind = kind) facts)

let known_stat_kinds =
  [ "section"; "subsection"; "status-value"; "convention"; "inline-edge";
    "exports"; "stanza"; "module-binding"; "value-binding"; "type-decl";
    "exception-decl"; "module-decl"; "open"; "comment";
    "typed-unit"; "typed-value"; "typed-type";
    "go-package"; "go-import"; "go-func"; "go-type"; "go-value"; "go-decl";
    "rust-crate"; "rust-module"; "rust-fn"; "rust-struct"; "rust-enum";
    "rust-trait"; "rust-type"; "rust-const"; "rust-macro"; "rust-union" ]

let run_stats dir quiet json =
  let ctx = build_context dir in
  let facts = ctx.Borge_rules.Rules.facts in
  let sections =
    List.filter
      (fun (f : Borge_facts.Facts.fact) ->
        f.kind = "section" || f.kind = "subsection")
      facts
  in
  let kinds =
    List.filter_map
      (fun k ->
        let n = count_kind facts k in
        if n > 0 then Some (k, n) else None)
      known_stat_kinds
  in
  let statuses =
    List.filter_map
      (fun s ->
        let n =
          List.length
            (List.filter
               (fun (f : Borge_facts.Facts.fact) -> fact_status f = Some s)
               sections)
        in
        if n > 0 then Some (s, n) else None)
          [ "planned"; "in-progress"; "partial"; "implemented"; "verified"; "needs-review"; "drifted"; "deprecated"; "blank" ]
  in
  if json then begin
    print_endline
      (Borge_json_out.Json_out.to_string
         (Borge_json_out.Json_out.stats ~facts:(List.length facts) ~kinds
            ~sections:(List.length sections) ~statuses));
    exit 0
  end;
  if not quiet then begin
    Printf.printf "borge stats - %d facts over '%s'\n\n" (List.length facts) dir;
    List.iter
      (fun k ->
        let n = count_kind facts k in
        if n > 0 then Printf.printf "  %-16s %4d\n" k n)
      known_stat_kinds;
    Printf.printf "\n  spec sections: %d\n" (List.length sections);
    List.iter
      (fun s ->
        let n =
          List.length
            (List.filter
               (fun (f : Borge_facts.Facts.fact) -> fact_status f = Some s)
               sections)
        in
        if n > 0 then Printf.printf "  %-16s %4d\n" s n)
          [ "planned"; "in-progress"; "partial"; "implemented"; "verified"; "needs-review"; "drifted"; "deprecated"; "blank" ]
  end;
  exit 0

let run_report dir quiet json =
  let ctx = build_context dir in
  let facts = ctx.Borge_rules.Rules.facts in
  let sections =
    List.filter
      (fun (f : Borge_facts.Facts.fact) ->
        f.kind = "section" || f.kind = "subsection")
      facts
  in
  let paths =
    List.sort_uniq String.compare
      (List.map (fun (f : Borge_facts.Facts.fact) -> f.path) sections)
  in
  let counts_for path status =
    List.length
      (List.filter
         (fun (f : Borge_facts.Facts.fact) ->
           f.path = path && fact_status f = Some status)
         sections)
  in
  let total_for status =
    List.length
      (List.filter
         (fun (f : Borge_facts.Facts.fact) -> fact_status f = Some status)
         sections)
  in
  let row path =
    Printf.sprintf "%-40s %7d %9d %11d %8d %10d" path
      (counts_for path "implemented") (counts_for path "verified")
      (counts_for path "in-progress") (counts_for path "planned")
      (counts_for path "deprecated")
  in
  if json then begin
    let rows =
      List.map
        (fun p ->
          {
            Borge_json_out.Json_out.path = p;
            implemented = counts_for p "implemented";
            verified = counts_for p "verified";
            in_progress = counts_for p "in-progress";
            planned = counts_for p "planned";
            deprecated = counts_for p "deprecated";
          })
        paths
    in
    let totals =
      {
        Borge_json_out.Json_out.path = "total";
        implemented = total_for "implemented";
        verified = total_for "verified";
        in_progress = total_for "in-progress";
        planned = total_for "planned";
        deprecated = total_for "deprecated";
      }
    in
    let total =
      totals.Borge_json_out.Json_out.implemented
      + totals.Borge_json_out.Json_out.verified
      + totals.Borge_json_out.Json_out.in_progress
      + totals.Borge_json_out.Json_out.planned
      + totals.Borge_json_out.Json_out.deprecated
    in
    let completion =
      if total = 0 then 0.0
      else
        float_of_int
          (totals.Borge_json_out.Json_out.implemented
          + totals.Borge_json_out.Json_out.verified)
        *. 100.0 /. float_of_int total
    in
    print_endline
      (Borge_json_out.Json_out.to_string
         (Borge_json_out.Json_out.report ~rows ~totals ~total ~completion));
    exit 0
  end;
  if not quiet then begin
    Printf.printf "Borge Report - %d .borg file(s) in '%s'\n\n" (List.length paths) dir;
    Printf.printf "%-40s %7s %9s %11s %8s %10s\n" "file" "implemented"
      "verified" "in-progress" "planned" "deprecated";
    Printf.printf "%s\n" (String.make 92 '-');
    List.iter (fun p -> print_endline (row p)) paths;
    Printf.printf "%s\n" (String.make 92 '-');
    print_endline
      (Printf.sprintf "%-40s %7d %9d %11d %8d %10d" "total"
         (total_for "implemented") (total_for "verified")
         (total_for "in-progress") (total_for "planned")
         (total_for "deprecated"));
    let total =
      List.fold_left
        (fun acc s -> acc + total_for s)
        0
        [ "implemented"; "verified"; "in-progress"; "planned"; "deprecated" ]
    in
    let done_ = total_for "implemented" + total_for "verified" in
    Printf.printf
      "\n%d implemented | %d verified | %d in-progress | %d planned | %d deprecated | %d total tracked\n"
      (total_for "implemented") (total_for "verified")
      (total_for "in-progress") (total_for "planned") (total_for "deprecated")
      total;
    if total > 0 then
      Printf.printf "Completion: %.1f%%\n"
        (float_of_int done_ *. 100.0 /. float_of_int total);
    let orphans = Borge_project.Project.orphans dir in
    if orphans <> [] then begin
      Printf.printf "\nOrphaned .borg files (no parent, no (no-inline)):\n";
      List.iter (fun p -> Printf.printf "  %s\n" p) orphans
    end
  end;
  exit 0

let stats_cmd =
  let run dir quiet json = run_stats dir quiet json in
  Cmd.v (Cmd.info "stats" ~doc:"projection over the fact store")
    Term.(const run $ check_dir $ quiet $ json_out)

let report_cmd =
  let run dir quiet json = run_report dir quiet json in
  Cmd.v (Cmd.info "report" ~doc:"status roll-up over the spec tree")
    Term.(const run $ check_dir $ quiet $ json_out)

(* ------------------------------------------------------------------ *)
(* book                                                                *)
(* ------------------------------------------------------------------ *)

let book_dir =
  Arg.(value & pos 0 string "." & info [] ~docv:"DIR"
         ~doc:"Source directory to print (defaults to the current directory)")

let book_stem =
  Arg.(value & opt string "borge-book" & info ["o"] ~docv:"STEM"
         ~doc:"Output stem: writes STEM.pdf and STEM.book.manifest")

let book_root =
  Arg.(value & opt (some string) None & info ["root"] ~docv:"FILE"
         ~doc:"Print exactly the inline subtree rooted at FILE")

let book_mode =
  Arg.(value
       & opt
           (enum [ ("workshop", Borge_book.Book_print.Workshop);
                   ("reader", Borge_book.Book_print.Reader) ])
           Borge_book.Book_print.Workshop
       & info ["mode"] ~docv:"MODE" ~doc:"Render register (workshop|reader)")

let book_print_cmd =
  let run dir stem root mode quiet =
    try
      let n =
        Borge_book.Book_print.print ~dir ~stem ~root ~mode
      in
      if not quiet then
        Printf.printf "wrote %s.pdf and %s.book.manifest (%d files)\n" stem stem n;
      exit 0
    with
    | Failure msg -> prerr_endline ("borge book: " ^ msg); exit 1
    | e -> prerr_endline ("borge book: " ^ Printexc.to_string e); exit 1
  in
  Cmd.v (Cmd.info "print" ~doc:"print the codebase as a paginated PDF book")
    Term.(const run $ book_dir $ book_stem $ book_root $ book_mode $ quiet)

let book_export_cmd =
  let run dir stem root mode quiet =
    try
      let nc, nk = Borge_book.Book_export.export ~dir ~stem ~root ~mode in
      if not quiet then
        Printf.printf "wrote %s.book.json (%d chapters, %d code chapters)\n"
          stem nc nk;
      exit 0
    with
    | Failure msg -> prerr_endline ("borge book: " ^ msg); exit 1
    | e -> prerr_endline ("borge book: " ^ Printexc.to_string e); exit 1
  in
  Cmd.v (Cmd.info "export" ~doc:"export the book as a deterministic JSON artifact")
    Term.(const run $ book_dir $ book_stem $ book_root $ book_mode $ quiet)

let book_cmd =
  Cmd.group (Cmd.info "book" ~doc:"print the codebase as a book")
    [ book_print_cmd; book_export_cmd ]

(* ------------------------------------------------------------------ *)
(* status render                                                       *)
(* ------------------------------------------------------------------ *)

let status_target =
  Arg.(value & pos 0 string "." & info [] ~docv:"PATH"
         ~doc:"A .borg file or directory to render/check")

let status_check =
  Arg.(value & flag & info ["check"]
         ~doc:"Check whether rendered statuses match without modifying files")

let status_evidence =
  Arg.(value & opt (some file) None & info ["evidence"] ~docv:"FILE"
         ~doc:"JSON evidence map for pure status derivation")

let run_status_render target check evidence quiet =
  let paths =
    if Sys.file_exists target && not (Sys.is_directory target) then [ target ]
    else Util.find_borg_files target
  in
  match Borge_facts.Status_render.run ~paths ~evidence_path:evidence ~check with
  | Error msg ->
      Printf.eprintf "borge status render: %s\n" msg;
      exit 2
  | Ok res ->
      if not quiet then begin
        List.iter
          (fun (d : Borge_facts.Status_render.diagnostic) ->
            let tag = match d.kind with `Refused -> "refused" | `Stale -> "stale" in
            Printf.eprintf "%s: %s#%s: %s\n" tag d.file d.section d.detail)
          res.diagnostics;
        if check then
          Printf.printf "status render --check: %d executable leaf(s), %d diagnostic(s)\n"
            res.checked_leaves (List.length res.diagnostics)
        else
          Printf.printf "status render: %d executable leaf(s), %d file(s) updated, %d diagnostic(s)\n"
            res.checked_leaves (List.length res.updated_files) (List.length res.diagnostics)
      end;
      exit (if res.diagnostics = [] then 0 else 1)

let status_render_cmd =
  let run target check evidence quiet =
    run_status_render target check evidence quiet
  in
  Cmd.v (Cmd.info "render" ~doc:"derive or check rendered statuses on executable leaves")
    Term.(const run $ status_target $ status_check $ status_evidence $ quiet)

let status_cmd =
  Cmd.group (Cmd.info "status" ~doc:"pure status derivation for executable leaves")
    [ status_render_cmd ]

(* ------------------------------------------------------------------ *)

let main =
  Cmd.group
    (Cmd.info "borge" ~version
       ~doc:"a fact store over code and specs, with rules as queries")
    [ balance_cmd; parse_cmd; fmt_cmd; print_cmd; nodes_cmd;
      normalize_cmd; inline_cmd; facts_cmd; check_cmd; drift_cmd;
      lint_cmd; stats_cmd; report_cmd; status_cmd; book_cmd; version_cmd ]

(* ------------------------------------------------------------------ *)
(* absent commands (docs/cli.borg, absent-commands)                    *)
(* ------------------------------------------------------------------ *)

(** The orchestration half of 1.0 is deleted, not hidden: these names
    are absent by contract (docs/architecture.borg, deletion-contract).
    Asking for one is a usage error that names the decision record
    instead of answering "unknown command". The contract list itself
    lives in [Util.Absent] so the tests can hold the CLI to it. *)
let () =
  match Util.Absent.of_argv Sys.argv with
  | Some name ->
      Printf.eprintf
        "borge: %s is absent by contract (docs/cli.borg, absent-commands);\n\
         see %s, decided 2026-10-26.\n"
        name Util.Absent.deprecation_doc;
      exit 2
  | None -> exit (Cmd.eval main)
