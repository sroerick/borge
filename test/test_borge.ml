(** Tests for the language plumbing and the fact layer. *)

let read = Util.read_file

(* Dune runs tests from _build/default/test; the source tree is three
   levels up. Tests that walk the project resolve that root explicitly. *)
let project_root () =
  let cwd = Sys.getcwd () in
  if Filename.basename cwd = "test" then "../../.." else "."

(* The corpus holds deliberately unformatted fixture inputs, not this
   project's spec files, so the project-wide language tests skip it. *)
let borg_files () =
  Util.find_borg_files (project_root ())
  |> List.filter (fun p -> Filename.basename (Filename.dirname p) <> "corpus")

(* --- language ------------------------------------------------------- *)

let test_roundtrip () =
  List.iter
    (fun path ->
      let once =
        Borge_lang.Print.print_file (Borge_lang.Parse.parse_file (read path))
      in
      let twice =
        Borge_lang.Print.print_file (Borge_lang.Parse.parse_file once)
      in
      Alcotest.(check string)
        (Printf.sprintf "%s: print is idempotent" path)
        once twice)
    (borg_files ())

let test_balance () =
  List.iter
    (fun path ->
      match Borge_lang.Balance.check (read path) with
      | Borge_lang.Balance.Balanced _ -> ()
      | Borge_lang.Balance.Imbalanced errs ->
          Alcotest.failf "%s: imbalanced: %s" path
            (String.concat "; "
               (List.map Borge_lang.Balance.string_of_error errs)))
    (borg_files ())

let test_inline_tree () =
  match Borge_project.Project.find_roots (project_root ()) with
  | [] -> Alcotest.fail "no root .borg file found"
  | roots ->
      List.iter
        (fun root ->
          match Borge_project.Project.build_tree root with
          | Ok tree ->
              Alcotest.(check bool) "tree non-empty" true
                (Borge_project.Project.tree_paths tree <> [])
          | Error _ -> Alcotest.failf "inline tree broken at %s" root)
        roots

(* --- compat corpus -------------------------------------------------- *)

let corpus_dir () =
  if Sys.file_exists "corpus" then "corpus"
  else Filename.concat (project_root ()) "test/corpus"

(** Vendored .borg inputs and their canonical output as produced by the
    borge 1.0 binary. This keeps the language-compat proof hermetic: the
    live oracle diff (scripts/compat-fmt.sh) needs the 1.0 binary, this
    test does not. *)
let test_corpus_golden () =
  let dir = corpus_dir () in
  let entries =
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
  in
  let inputs =
    List.filter (fun f -> Filename.check_suffix f ".borg") entries
  in
  Alcotest.(check bool) "corpus is non-empty" true (inputs <> []);
  List.iter
    (fun f ->
      let input = Util.read_file (Filename.concat dir f) in
      let expected =
        Util.read_file (Filename.concat (Filename.concat dir "expected") f)
      in
      let actual =
        Borge_lang.Print.print_file (Borge_lang.Parse.parse_file input)
      in
      Alcotest.(check string) f expected actual)
    inputs

(** 1.0 printed value-less annotated comments as (* author (|) *), which
    its own lexer cannot read back. 2.0 prints them without a value part,
    so fmt stays round-trip safe. This is a recorded divergence
    (docs/sexp.borg, printer). *)
let test_valueless_comment_roundtrip () =
  let src = "(project p\n (* todo *)\n (doc (|x|)))\n" in
  let printed =
    Borge_lang.Print.print_file (Borge_lang.Parse.parse_file src)
  in
  let contains needle haystack =
    let n = String.length needle and h = String.length haystack in
    let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
    go 0
  in
  Alcotest.(check bool) "no empty verbatim in output" false
    (contains "(|)" printed);
  (match Borge_lang.Parse.parse_file printed with
  | _ -> ()
  | exception _ -> Alcotest.fail "fixed comment output must reparse")

(* --- facts ---------------------------------------------------------- *)

let sample =
  {|(project demo
 (convention ocaml-dune)
 (doc (|demo project|))
 (inline "docs/x.borg")
 (section thing
  (* roerick note (|a human note|) *)
  (status planned)
  (doc (|a thing|)))
)|}

let test_facts_vocabulary () =
  let file = Borge_lang.Parse.parse_file sample in
  let facts = Borge_facts.Spec_facts.of_file ~path:"demo.borg" file in
  let kinds = List.map (fun (f : Borge_facts.Facts.fact) -> f.kind) facts in
  List.iter
    (fun k -> Alcotest.(check bool) k true (List.mem k kinds))
    [ "section"; "status-value"; "convention"; "inline-edge"; "comment" ]

let facts_of_project () =
  Util.find_borg_files (project_root ())
  |> List.concat_map (fun path ->
         Borge_facts.Spec_facts.of_file ~path
           (Borge_lang.Parse.parse_file (read path)))

let test_facts_deterministic () =
  let once = List.map Borge_facts.Facts.to_string (facts_of_project ()) in
  let twice = List.map Borge_facts.Facts.to_string (facts_of_project ()) in
  Alcotest.(check (list string)) "two runs agree" once twice

let test_facts_parse_back () =
  List.iter
    (fun f ->
      let line = Borge_facts.Facts.to_string f in
      match Borge_lang.Parse.parse_file (line ^ "\n") with
      | file_ast ->
          Alcotest.(check int)
            (Printf.sprintf "single form: %s" line)
            1 (List.length file_ast.top_level)
      | exception Borge_lang.Error.Parse_error e ->
          Alcotest.failf "unparseable fact %s: %s" line e.message)
    (facts_of_project ())

let test_facts_store () =
  let t = Borge_facts.Facts.create () in
  let pos = { Borge_lang.Ast.line = 1; col = 1; offset = 0 } in
  List.iter
    (fun kind ->
      Borge_facts.Facts.add t
        (Borge_facts.Facts.make ~kind ~path:"x.borg" ~pos ~payload:[]))
    [ "section"; "comment"; "section" ];
  Alcotest.(check int) "count" 3 (Borge_facts.Facts.count t);
  Alcotest.(check int) "by_kind" 2
    (List.length (Borge_facts.Facts.by_kind t "section"))

(* --- ocaml adapter -------------------------------------------------- *)

let ml_sample =
  {|
let x = 1
let rec f y = y
type t = A | B
exception E
module M = struct end
open Printf
(* a comment *)
|}

let mli_sample = {|
val x : int
type t
exception E
|}

let kinds_of facts =
  List.map (fun (f : Borge_facts.Facts.fact) -> f.kind) facts

let test_ocaml_facts () =
  let facts =
    Borge_adapters.Ocaml_facts.of_string ~path:"lib/demo.ml"
      ~is_interface:false ml_sample
  in
  let kinds = kinds_of facts in
  List.iter
    (fun k -> Alcotest.(check bool) k true (List.mem k kinds))
    [ "module-binding"; "value-binding"; "type-decl"; "exception-decl";
      "module-decl"; "open"; "comment" ];
  let bindings =
    List.filter
      (fun (f : Borge_facts.Facts.fact) -> f.kind = "value-binding")
      facts
  in
  Alcotest.(check int) "x and f" 2 (List.length bindings);
  let module_binding =
    List.find
      (fun (f : Borge_facts.Facts.fact) -> f.kind = "module-binding")
      facts
  in
  match module_binding.payload with
  | Borge_lang.Ast.Atom (_, "Demo") :: _ -> ()
  | _ -> Alcotest.fail "module-binding carries the capitalized file module name"

let test_ocaml_interface_facts () =
  let facts =
    Borge_adapters.Ocaml_facts.of_string ~path:"lib/demo.mli"
      ~is_interface:true mli_sample
  in
  let module_binding =
    List.find
      (fun (f : Borge_facts.Facts.fact) -> f.kind = "module-binding")
      facts
  in
  let s =
    String.concat " "
      (List.map Borge_facts.Facts.compact module_binding.payload)
  in
  Alcotest.(check bool) "in-interface true" true
    (try
       ignore (Str.search_forward (Str.regexp_string "in-interface true") s 0);
       true
     with Not_found -> false)

(* --- dune adapter -------------------------------------------------- *)

let dune_sample =
  {|(library
 (name demo)
 (modules a b)
 (libraries str unix))
(executable
 (name main)
 (libraries demo))
(test
 (name demo_test)
 (libraries alcotest))
|}

let test_dune_facts () =
  let facts =
    Borge_adapters.Dune_facts.of_string ~path:"lib/dune" dune_sample
  in
  Alcotest.(check int) "three stanzas" 3 (List.length facts);
  let kinds =
    List.map
      (fun (f : Borge_facts.Facts.fact) ->
        String.concat " " (List.map Borge_facts.Facts.compact f.payload))
      facts
  in
  let joined = String.concat " | " kinds in
  List.iter
    (fun needle ->
      Alcotest.(check bool) needle true
        (try
           ignore (Str.search_forward (Str.regexp_string needle) joined 0);
           true
         with Not_found -> false))
    [ "library (name demo)"; "modules (a b)"; "libraries (str unix)";
      "executables (name main)"; "test (name demo_test)" ]

(* --- rules ---------------------------------------------------------- *)

let pos line col = { Borge_lang.Ast.line; col; offset = 0 }

let atom s = Borge_lang.Ast.Atom (pos 1 1, s)
let lst xs = Borge_lang.Ast.List (pos 1 1, xs)

let fact kind path p payload =
  Borge_facts.Facts.make ~kind ~path ~pos:p ~payload

let ctx_of facts =
  {
    Borge_rules.Rules.facts = facts;
    borg_files = [];
    ocaml_files = [];
    root = ".";
  }

let test_rule_orphan_section () =
  let facts =
    [
      fact "section" "x.borg" (pos 3 1)
        [ atom "thing"; lst [ atom "status"; atom "bogus" ] ];
      fact "section" "x.borg" (pos 5 1) [ atom "other" ];
      (* partial is part of the vocabulary: pp-borge's work index and
         borge report both carry it, so lint must not call it unknown *)
      fact "section" "x.borg" (pos 7 1)
        [ atom "half"; lst [ atom "status"; atom "partial" ] ];
    ]
  in
  let issues = Borge_rules.Spec_rules.orphan_section (ctx_of facts) in
  Alcotest.(check int) "unknown and missing status" 2 (List.length issues)

(* A top-level section without its own status inherits the project status
   (the first status before any section), as pp-borge's work index reads it.
   A subsection does not inherit, and a status after the first section is a
   section's, not the project's. *)
let test_rule_orphan_section_inherits_project_status () =
  let facts =
    [
      fact "status-value" "p.borg" (pos 3 2) [ atom "partial" ];
      fact "section" "p.borg" (pos 5 2) [ atom "wrapper" ];
      fact "subsection" "p.borg" (pos 7 3) [ atom "child" ];
      fact "section" "q.borg" (pos 2 2) [ atom "first" ];
      fact "status-value" "q.borg" (pos 3 3) [ atom "planned" ];
      fact "section" "q.borg" (pos 9 2) [ atom "second" ];
    ]
  in
  let issues = Borge_rules.Spec_rules.orphan_section (ctx_of facts) in
  Alcotest.(check (list string)) "only the subsection and q's sections"
    [ "section child has no status"; "section first has no status";
      "section second has no status" ]
    (List.sort compare
       (List.map (fun (i : Borge_rules.Rules.issue) -> i.message) issues))

let test_rule_module_has_spec () =
  let stanza =
    fact "stanza" "lib/dune" (pos 1 1)
      [ atom "library"; lst [ atom "name"; atom "demo" ];
        lst [ atom "modules"; lst [ atom "a"; atom "b" ] ] ]
  in
  let section_a =
    fact "section" "d.borg" (pos 1 1)
      [ atom "a"; lst [ atom "status"; atom "planned" ];
        lst [ atom "doc-exists"; atom "true" ] ]
  in
  Alcotest.(check int) "a and b unspecced" 2
    (List.length (Borge_rules.Ocaml_rules.module_has_spec (ctx_of [ stanza ])));
  Alcotest.(check int) "b unspecced" 1
    (List.length
       (Borge_rules.Ocaml_rules.module_has_spec (ctx_of [ stanza; section_a ])))

let test_rule_surface_drift () =
  let exports =
    fact "exports" "d.borg" (pos 1 1)
      [ atom "demo"; lst [ atom "a"; atom "b" ] ]
  in
  let vb name =
    fact "value-binding" "lib/demo.ml" (pos 1 1)
      [ atom name; lst [ atom "rec"; atom "false" ] ]
  in
  let issues =
    Borge_rules.Ocaml_rules.surface_drift (ctx_of [ exports; vb "a"; vb "c" ])
  in
  (* b exported but undefined; c defined but not exported *)
  Alcotest.(check int) "two drift issues" 2 (List.length issues)

(* Two projects in one tree can each hold a module with the same name
   (borge/lib/lang/ast.ml and pp/lisp/lib/ast.ml). A spec section
   describes the definition file nearest it, so the far project's
   definitions are not this section's surface and must not drift. *)
let test_rule_surface_drift_nearest_module () =
  let exports =
    fact "exports" "borge/docs/sexp.borg" (pos 1 1)
      [ atom "ast"; lst [ atom "pos"; atom "sexp" ] ]
  in
  let vb path name =
    fact "value-binding" path (pos 1 1)
      [ atom name; lst [ atom "rec"; atom "false" ] ]
  in
  let issues =
    Borge_rules.Ocaml_rules.surface_drift
      (ctx_of
         [
           exports;
           vb "borge/lib/lang/ast.ml" "pos";
           vb "borge/lib/lang/ast.ml" "sexp";
           vb "pp/lisp/lib/ast.ml" "interp_error";
         ])
  in
  Alcotest.(check int) "the far module is not this spec's surface" 0
    (List.length issues)

let test_rule_orphan_source () =
  let stanza =
    fact "stanza" "lib/dune" (pos 1 1)
      [ atom "library"; lst [ atom "name"; atom "demo" ];
        lst [ atom "modules"; lst [ atom "a" ] ] ]
  in
  let ctx =
    {
      (ctx_of [ stanza ]) with
      Borge_rules.Rules.ocaml_files = [ "lib/a.ml"; "lib/b.ml" ];
    }
  in
  let issues = Borge_rules.Ocaml_rules.orphan_source ctx in
  Alcotest.(check int) "b is unclaimed" 1 (List.length issues)

let test_rule_orphan_source_include_subdirs () =
  let lib_stanza =
    fact "stanza" "lib/dune" (pos 1 1)
      [ atom "library"; lst [ atom "name"; atom "demo" ];
        lst [ atom "modules"; lst [ atom "a" ] ] ]
  in
  let include_subdirs =
    fact "stanza" "lib/dune" (pos 2 1)
      [ atom "include-subdirs"; lst [ atom "mode"; atom "unqualified" ] ]
  in
  let sub_stanza =
    fact "stanza" "lib/sub/dune" (pos 1 1)
      [ atom "library"; lst [ atom "name"; atom "demo_sub" ];
        lst [ atom "modules"; lst [ atom "c" ] ] ]
  in
  let ctx =
    {
      (ctx_of [ lib_stanza; include_subdirs; sub_stanza ]) with
      Borge_rules.Rules.ocaml_files =
        [ "lib/a.ml"; "lib/b.ml"; "lib/sub/c.ml"; "lib/sub/d.ml" ];
    }
  in
  (* b is excluded by the explicit modules list; d is excluded by the
     nearest dune file (lib/sub) whose modules list does not name it. *)
  Alcotest.(check int) "b and d unclaimed" 2
    (List.length (Borge_rules.Ocaml_rules.orphan_source ctx))

let test_rule_comment_integrity () =
  let baseline =
    {|(project demo
 (* roerick note (|keep me|) *)
 (doc (|x|))
 (* agent note (|temp|) *)
 (section s
  (status planned)))
|}
  in
  let current =
    {|(project demo
 (doc (|x|))
 (section s
  (status planned)))
|}
  in
  let deleted =
    Borge_rules.Spec_rules.deleted_human_comments ~baseline ~current
  in
  Alcotest.(check int) "only the human comment counts" 1
    (List.length deleted);
  match deleted with
  | [ (_, text) ] -> Alcotest.(check string) "text" "keep me" text
  | _ -> Alcotest.fail "expected exactly one deleted comment"

(* --- cli surfaces ---------------------------------------------------- *)

let test_count_sections () =
  let src =
    {|(project p
 (status planned)
 (section a (status implemented))
 (section b (status planned))
 (subsection c))
|}
  in
  let file = Borge_lang.Parse.parse_file src in
  Alcotest.(check int) "project children count" 3
    (Borge_project.Project.count_sections file)

let json_payloads () =
  let issue : Borge_rules.Rules.issue =
    {
      rule = "r";
      severity = Borge_rules.Rules.Warning;
      path = "a.borg";
      pos = None;
      message = "m";
    }
  in
  let row : Borge_json_out.Json_out.row =
    {
      path = "a.borg";
      implemented = 1;
      verified = 0;
      in_progress = 0;
      planned = 1;
      deprecated = 0;
    }
  in
  [ Borge_json_out.Json_out.balance_ok ~max_depth:3;
    Borge_json_out.Json_out.balance_errors [ "unclosed ( at line 2" ];
    Borge_json_out.Json_out.parse_ok ~project:(Some "p") ~sections:2
      ~statuses:[ ("planned", 1) ];
    Borge_json_out.Json_out.parse_error ~path:"a.borg" ~line:1 ~col:2
      ~message:"bad";
    Borge_json_out.Json_out.issues [ issue ];
    Borge_json_out.Json_out.stats ~facts:3 ~kinds:[ ("section", 2) ] ~sections:2
      ~statuses:[ ("planned", 2) ];
    Borge_json_out.Json_out.report ~rows:[ row ] ~totals:row ~total:2
      ~completion:50.0 ]

let test_json_stable () =
  List.iter
    (fun v ->
      let once = Borge_json_out.Json_out.to_string v in
      Alcotest.(check string) "stable" once
        (Borge_json_out.Json_out.to_string v);
      match Yojson.Safe.from_string once with _ -> ())
    (json_payloads ())

let test_version_matches_dune_project () =
  let candidates = [ "../dune-project"; "dune-project"; "../../dune-project" ] in
  let text =
    match
      List.find_map (fun p -> try Some (read p) with _ -> None) candidates
    with
    | Some t -> t
    | None -> Alcotest.fail "dune-project not readable from the test sandbox"
  in
  let re = Str.regexp "(version[ \t\n]+\\([^)]+\\))" in
  ignore (Str.search_forward re text 0);
  Alcotest.(check string) "version" (Str.matched_group 1 text)
    Borge_version.Version.v

let () =
  Alcotest.run "borge"
    [ ( "language",
        [ Alcotest.test_case "roundtrip idempotent" `Quick test_roundtrip;
          Alcotest.test_case "balance" `Quick test_balance;
          Alcotest.test_case "compat corpus" `Quick test_corpus_golden;
          Alcotest.test_case "value-less comment roundtrip" `Quick
            test_valueless_comment_roundtrip ] );
      ("tree", [ Alcotest.test_case "inline tree coherent" `Quick test_inline_tree ]);
      ( "facts",
        [ Alcotest.test_case "vocabulary coverage" `Quick test_facts_vocabulary;
          Alcotest.test_case "deterministic" `Quick test_facts_deterministic;
          Alcotest.test_case "facts parse back" `Quick test_facts_parse_back;
          Alcotest.test_case "store queries" `Quick test_facts_store ] );
      ( "ocaml",
        [ Alcotest.test_case "parsetree facts" `Quick test_ocaml_facts;
          Alcotest.test_case "interface facts" `Quick test_ocaml_interface_facts ] );
      ("dune", [ Alcotest.test_case "stanza facts" `Quick test_dune_facts ]);
      ( "rules",
        [ Alcotest.test_case "orphan-section" `Quick test_rule_orphan_section;
          Alcotest.test_case "orphan-section inherits project status" `Quick
            test_rule_orphan_section_inherits_project_status;
          Alcotest.test_case "module-has-spec" `Quick test_rule_module_has_spec;
          Alcotest.test_case "surface-drift" `Quick test_rule_surface_drift;
          Alcotest.test_case "surface-drift nearest module" `Quick
            test_rule_surface_drift_nearest_module;
          Alcotest.test_case "orphan-source" `Quick test_rule_orphan_source;
          Alcotest.test_case "orphan-source include_subdirs" `Quick
            test_rule_orphan_source_include_subdirs;
            Alcotest.test_case "comment-integrity" `Quick test_rule_comment_integrity ] );
        ( "cli",
          [ Alcotest.test_case "count sections" `Quick test_count_sections;
            Alcotest.test_case "json stable" `Quick test_json_stable;
            Alcotest.test_case "version matches dune-project" `Quick
              test_version_matches_dune_project ] ) ]
