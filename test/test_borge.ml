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

let test_inline_fact_preserves_absolute_parent () =
  let facts =
    Borge_facts.Spec_facts.of_file ~path:"/tmp/project/root.borg"
      (Borge_lang.Parse.parse_file
         {|(project root (inline "docs/x.borg"))|})
  in
  let edge =
    List.find
      (fun (f : Borge_facts.Facts.fact) -> f.kind = "inline-edge")
      facts
  in
  let child =
    match List.rev edge.Borge_facts.Facts.payload with
    | Borge_lang.Ast.String (_, Borge_lang.Ast.Quoted q) :: _ -> q.q_content
    | _ -> Alcotest.fail "inline child is not a string"
  in
  Alcotest.(check string) "absolute inline child preserved"
    "/tmp/project/docs/x.borg" child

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

let execution_sample =
  {|(project execution-sample
 (status planned)
 (section interface
  (status planned)
  (subsection library
   (status planned)
   (subsection package
    (doc "package")
    (status planned)
    (execution (scope m1) (kind code))
    (verify (test "build the package")))
   (subsection package-smoke
    (doc "package smoke")
    (status planned)
    (execution
     (scope m1)
     (kind test)
     (depends "spec.example#interface/library/package"))
    (verify (test "run the package smoke test"))))))
|}

let execution_facts_at path source =
  Borge_facts.Spec_facts.of_file ~path
    (Borge_lang.Parse.parse_file source)

let execution_facts = execution_facts_at "execution.borg"

let string_contains needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let test_execution_facts () =
  let rendered =
    List.map Borge_facts.Facts.to_string (execution_facts execution_sample)
  in
  Alcotest.(check bool) "full nested package path" true
    (List.exists
       (string_contains
          "(path-segment \"interface\") (path-segment \"library\") (path-segment \"package\")")
       rendered);
  Alcotest.(check bool) "package execution metadata" true
    (List.exists
       (fun line ->
         string_contains "(execution-scope \"m1\")" line
         && string_contains "(execution-kind \"code\")" line)
       rendered);
  Alcotest.(check bool) "dependency metadata" true
    (List.exists
       (string_contains
          "(depends \"spec.example#interface/library/package\")")
       rendered);
  Alcotest.(check bool) "library is not executable" true
    (List.exists
       (fun line ->
         string_contains "(path-segment \"library\")" line
         && string_contains "(execution-declared false)" line
         && string_contains "(verification-declared false)" line)
       rendered);
  Alcotest.(check bool) "no verification prose in facts" false
    (List.exists (string_contains "build the package") rendered);
  Alcotest.(check int) "valid nested code and test leaves" 0
    (List.length
       (Borge_rules.Spec_rules.execution_contract
          (ctx_of (execution_facts execution_sample))))

let execution_issue_count source =
  List.length
    (Borge_rules.Spec_rules.execution_contract
       (ctx_of (execution_facts source)))

let test_execution_contract_scopes_ancestry_to_each_file () =
  let leaf =
    {|(project leaf
 (section shared
  (execution (scope m1) (kind code))
  (verify (test "verify leaf"))))|}
  in
  let unrelated_child =
    {|(project other
 (section shared
  (subsection child
   (status planned))))|}
  in
  Alcotest.(check int) "another file cannot make this leaf an aggregate" 0
    (List.length
       (Borge_rules.Spec_rules.execution_contract
          (ctx_of
             (execution_facts_at "a.borg" leaf
              @ execution_facts_at "b.borg" unrelated_child))));
  Alcotest.(check int) "a same-file child still rejects the aggregate" 1
    (List.length
       (Borge_rules.Spec_rules.execution_contract
          (ctx_of
             (execution_facts_at "a.borg" leaf
              @ execution_facts_at "a.borg" unrelated_child))))

let test_execution_contract_rejects_aggregate () =
  let source =
    {|(project bad
 (execution (scope m1) (kind code))
 (section wrapper
  (execution (scope m1) (kind code))
  (verify (test "wrapper verify"))
  (subsection child
   (status planned))))|}
  in
  Alcotest.(check int) "aggregate execution is rejected" 1
    (execution_issue_count source)

let test_execution_contract_rejects_missing_scope_and_verify () =
  let source =
    {|(project bad
 (section leaf
  (execution (kind code))))|}
  in
  Alcotest.(check int) "missing scope and own verify" 2
    (execution_issue_count source)

let test_execution_contract_rejects_empty_verify () =
  let source =
    {|(project bad
 (section leaf
  (execution (scope m1) (kind code))
  (verify)))|}
  in
  Alcotest.(check int) "empty verification is no verification" 1
    (execution_issue_count source)

let test_execution_contract_rejects_bad_kind () =
  let source =
    {|(project bad
 (section leaf
  (execution (scope m1) (kind epic))
  (verify (test "verify leaf"))))|}
  in
  Alcotest.(check int) "unknown execution kind" 1
    (execution_issue_count source)

let test_execution_contract_rejects_duplicate_declarations () =
  let source =
    {|(project bad
 (section leaf
  (execution (scope m1) (kind code))
  (execution (scope m1) (kind code))
  (verify (test "verify leaf"))))|}
  in
  Alcotest.(check int) "duplicate execution declarations" 3
    (execution_issue_count source)

let test_execution_contract_rejects_duplicate_dependencies () =
  let source =
    {|(project bad
 (section leaf
  (execution
   (scope m1)
   (kind test)
   (depends "spec.example#chapter/code")
   (depends "spec.example#chapter/code"))
  (verify (test "verify leaf"))))|}
  in
  Alcotest.(check int) "duplicate dependencies" 1
    (execution_issue_count source)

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

(* --- adapter contract ---------------------------------------------- *)

let adapters =
  [
    Borge_adapters.Ocaml_facts.adapter;
    Borge_adapters.Dune_facts.adapter;
    Borge_adapters.Typedtree_facts.adapter;
    Borge_adapters.Go_facts.adapter;
    Borge_adapters.Rust_facts.adapter;
  ]

let test_adapter_contract () =
  List.iter
    (fun (adapter : Borge_adapters.Adapter.t) ->
      Alcotest.(check bool)
        (Printf.sprintf "%s declares a p0/p1 depth" adapter.name)
        true
        (adapter.depth = Borge_adapters.Adapter.Parse
        || adapter.depth = Borge_adapters.Adapter.Typed);
      Alcotest.(check bool)
        (Printf.sprintf "%s publishes its depth as a string" adapter.name)
        true
        (Borge_adapters.Adapter.string_of_depth adapter.depth = "p0"
        || Borge_adapters.Adapter.string_of_depth adapter.depth = "p1"))
    adapters;
  (* predicates: convention declaration plus file extension *)
  let ocaml = Borge_adapters.Ocaml_facts.adapter in
  let dune = Borge_adapters.Dune_facts.adapter in
  let go = Borge_adapters.Go_facts.adapter in
  let rust = Borge_adapters.Rust_facts.adapter in
  Alcotest.(check bool) "ocaml claims .ml" true
    (ocaml.belongs ~convention:"ocaml-dune" ~path:"lib/a.ml");
  Alcotest.(check bool) "ocaml claims .mli" true
    (ocaml.belongs ~convention:"ocaml-dune" ~path:"lib/a.mli");
  Alcotest.(check bool) "ocaml rejects .borg" false
    (ocaml.belongs ~convention:"ocaml-dune" ~path:"a.borg");
  Alcotest.(check bool) "ocaml rejects other conventions" false
    (ocaml.belongs ~convention:"go-modules" ~path:"lib/a.ml");
  Alcotest.(check bool) "dune claims dune files" true
    (dune.belongs ~convention:"ocaml-dune" ~path:"lib/dune");
  Alcotest.(check bool) "dune rejects .ml" false
    (dune.belongs ~convention:"ocaml-dune" ~path:"lib/a.ml");
  let typed = Borge_adapters.Typedtree_facts.adapter in
  Alcotest.(check bool) "typedtree claims .cmt" true
    (typed.belongs ~convention:"ocaml-dune" ~path:"_build/default/lib/a.cmt");
  Alcotest.(check bool) "typedtree claims .cmti" true
    (typed.belongs ~convention:"ocaml-dune" ~path:"_build/default/lib/a.cmti");
  Alcotest.(check bool) "typedtree rejects .ml" false
    (typed.belongs ~convention:"ocaml-dune" ~path:"lib/a.ml");
  Alcotest.(check bool) "typedtree rejects other conventions" false
    (typed.belongs ~convention:"go-modules" ~path:"_build/default/lib/a.cmt");
  (* Go and Rust conventions and predicates (docs/adapters.borg, other-languages) *)
  Alcotest.(check bool) "go claims .go" true
    (go.belongs ~convention:"go-modules" ~path:"pkg/a.go");
  Alcotest.(check bool) "go claims go.mod" true
    (go.belongs ~convention:"go-modules" ~path:"go.mod");
  Alcotest.(check bool) "go claims .go-facts.json" true
    (go.belongs ~convention:"go-modules" ~path:"pkg/out.go-facts.json");
  Alcotest.(check bool) "go rejects ocaml convention" false
    (go.belongs ~convention:"ocaml-dune" ~path:"pkg/a.go");
  Alcotest.(check bool) "go rejects .rs" false
    (go.belongs ~convention:"go-modules" ~path:"src/lib.rs");
  Alcotest.(check bool) "rust claims .rs" true
    (rust.belongs ~convention:"rust-cargo" ~path:"src/lib.rs");
  Alcotest.(check bool) "rust claims Cargo.toml" true
    (rust.belongs ~convention:"rust-cargo" ~path:"Cargo.toml");
  Alcotest.(check bool) "rust claims .rustdoc.json" true
    (rust.belongs ~convention:"rust-cargo" ~path:"doc/crate.rustdoc.json");
  Alcotest.(check bool) "rust rejects go convention" false
    (rust.belongs ~convention:"go-modules" ~path:"src/lib.rs");
  Alcotest.(check bool) "rust rejects .go" false
    (rust.belongs ~convention:"rust-cargo" ~path:"pkg/a.go");
  (* Adapter.select dispatches by convention + path + depth *)
  let names xs = List.map (fun (a : Borge_adapters.Adapter.t) -> a.name) xs in
  Alcotest.(check (list string)) "select go adapter" [ "go" ]
    (names
       (Borge_adapters.Adapter.select ~needed:Borge_adapters.Adapter.Parse
          ~convention:"go-modules" ~path:"cmd/main.go" adapters));
  Alcotest.(check (list string)) "select rust adapter" [ "rust" ]
    (names
       (Borge_adapters.Adapter.select ~needed:Borge_adapters.Adapter.Parse
          ~convention:"rust-cargo" ~path:"src/lib.rs" adapters));
  (* Convention registry carries ocaml-dune, go-modules, rust-cargo *)
  Alcotest.(check (list string)) "registered conventions"
    [ "ocaml-dune"; "go-modules"; "rust-cargo" ]
    (List.map (fun (c : Convention.t) -> c.name) Convention.all);
  Alcotest.(check bool) "go_modules matches .go" true
    (Convention.is_component Convention.go_modules "pkg/server.go");
  Alcotest.(check bool) "rust_cargo matches .rs" true
    (Convention.is_component Convention.rust_cargo "src/lib.rs")

(* A failing adapter yields zero facts plus an advisory, never an abort. *)
let test_adapter_degrades () =
  List.iter
    (fun (adapter : Borge_adapters.Adapter.t) ->
      Alcotest.(check int)
        (Printf.sprintf "%s degrades bad input to zero facts" adapter.name)
        0
        (List.length
           (Borge_adapters.Adapter.run adapter ~path:"broken.src" "( unbalanced")))
    adapters;
  (* Typedtree specifically degrades both missing and corrupt .cmt files cleanly. *)
  let typed = Borge_adapters.Typedtree_facts.adapter in
  Alcotest.(check int) "typedtree degrades missing .cmt to zero facts" 0
    (List.length
       (Borge_adapters.Adapter.run typed ~path:"/nonexistent/missing.cmt" ""));
  let tmp = Filename.temp_file "borge_bad_" ".cmt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove tmp with _ -> ())
    (fun () ->
      Util.write_file tmp "not a valid cmt archive";
      Alcotest.(check int) "typedtree degrades corrupt .cmt to zero facts" 0
        (List.length (Borge_adapters.Adapter.run typed ~path:tmp "")))

(* --- typedtree p1 gating ------------------------------------------- *)

(* dune compiles with -bin-annot, so typed archives exist under _build;
   the nearest one is enough to prove the p1 extractor really reads cmts. *)
let cmt_dir () =
  List.find_opt (fun d -> Util.find_cmt_files d <> [])
    [ "../lib/adapters"; "../lib/rules"; "../lib/facts"; ".." ]

let fact_kinds facts =
  List.map (fun (f : Borge_facts.Facts.fact) -> f.kind) facts

let test_rule_depth_requirement () =
  let rule id depth = { Borge_rules.Rules.id; severity = Warning; depth; run = (fun _ -> []) } in
  Alcotest.(check bool) "p0-only rules require p0" true
    (Borge_rules.Rules.required_depth [ rule "a" Borge_rules.Rules.P0 ] = Borge_rules.Rules.P0);
  Alcotest.(check bool) "one p1 rule raises the requirement" true
    (Borge_rules.Rules.required_depth
       [ rule "a" Borge_rules.Rules.P0; rule "b" Borge_rules.Rules.P1 ]
     = Borge_rules.Rules.P1);
  (* the shipped packs are p0, so a plain check pays no typed cost *)
  Alcotest.(check bool) "default rule packs are p0" true
    (Borge_rules.Rules.required_depth
       (Borge_rules.Spec_rules.spec_rules @ Borge_rules.Ocaml_rules.ocaml_rules)
     = Borge_rules.Rules.P0)

let test_typedtree_gating () =
  let typed = Borge_adapters.Typedtree_facts.adapter in
  Alcotest.(check string) "typed adapter declares p1" "p1"
    (Borge_adapters.Adapter.string_of_depth typed.depth);
  Alcotest.(check bool) "p0 run does not enable the p1 adapter" false
    (Borge_adapters.Adapter.enabled ~needed:Borge_adapters.Adapter.Parse typed);
  Alcotest.(check bool) "p1 run enables the p1 adapter" true
    (Borge_adapters.Adapter.enabled ~needed:Borge_adapters.Adapter.Typed typed);
  (* Test against the Dune project root (which holds _build/default/...) so we
     prove find_cmt_files actually discovers archives from a project root! *)
  let root = project_root () in
  let dir =
    if Util.find_cmt_files root <> [] then Some root else cmt_dir ()
  in
  match dir with
  | None -> Alcotest.fail "no .cmt found: dune must build with -bin-annot"
  | Some dir ->
      Alcotest.(check int) "p0 run extracts zero typed facts" 0
        (List.length
           (Borge_adapters.Typedtree_facts.collect
              ~depth:Borge_adapters.Adapter.Parse dir));
      let facts =
        Borge_adapters.Typedtree_facts.collect
          ~depth:Borge_adapters.Adapter.Typed dir
      in
      let facts2 =
        Borge_adapters.Typedtree_facts.collect
          ~depth:Borge_adapters.Adapter.Typed dir
      in
      Alcotest.(check bool) "p1 run emits typed facts" true (facts <> []);
      Alcotest.(check int) "p1 run is deterministic" (List.length facts) (List.length facts2);
      let kinds = fact_kinds facts in
      Alcotest.(check bool) "emits typed-unit" true (List.mem "typed-unit" kinds);
      Alcotest.(check bool) "emits typed-value or typed-type" true
        (List.mem "typed-value" kinds || List.mem "typed-type" kinds);
      Alcotest.(check bool) "typed facts name sources, not archives" true
        (List.for_all
           (fun (f : Borge_facts.Facts.fact) ->
             not
               (Filename.check_suffix f.path ".cmt"
               || Filename.check_suffix f.path ".cmti"))
           facts)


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

(* Two dune projects can each hold a demo.ml. Only the definitions in the
   spec file's own dune project are that section's subject; a sibling
   project's module of the same name is not drift. *)
let test_rule_surface_drift_scoped_to_dune_project () =
  let dir = Filename.temp_file "borge_drift_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  List.iter
    (fun sub -> Unix.mkdir (Filename.concat dir sub) 0o755)
    [ "a"; "b"; "a/docs"; "a/lib"; "b/lib" ];
  List.iter
    (fun path -> close_out (open_out (Filename.concat dir path)))
    [ "a/dune-project"; "b/dune-project"; "a/lib/demo.ml"; "b/lib/demo.ml" ];
  let exports =
    fact "exports" "a/docs/d.borg" (pos 1 1)
      [ atom "demo"; lst [ atom "a" ] ]
  in
  let vb name path =
    fact "value-binding" path (pos 1 1)
      [ atom name; lst [ atom "rec"; atom "false" ] ]
  in
  let ctx facts = { (ctx_of facts) with Borge_rules.Rules.root = dir } in
  let same =
    Borge_rules.Ocaml_rules.surface_drift
      (ctx [ exports; vb "a" "a/lib/demo.ml" ])
  in
  Alcotest.(check int) "no drift inside one dune project" 0
    (List.length same);
  let cross =
    Borge_rules.Ocaml_rules.surface_drift
      (ctx [ exports; vb "a" "a/lib/demo.ml"; vb "z" "b/lib/demo.ml" ])
  in
  Alcotest.(check int) "a sibling project's demo.ml is not this section" 0
    (List.length cross);
  List.iter
    (fun path -> Sys.remove (Filename.concat dir path))
    [ "a/lib/demo.ml"; "b/lib/demo.ml" ];
  List.iter
    (fun path -> Sys.remove (Filename.concat dir path))
    [ "a/dune-project"; "b/dune-project" ];
  List.iter
    (fun sub -> Unix.rmdir (Filename.concat dir sub))
    [ "a/lib"; "b/lib"; "a/docs"; "a"; "b" ];
  Unix.rmdir dir

(* A scan rooted at an absolute path hands every fact an absolute path of
   its own, which the scan root may or may not prefix. The project walk has
   to name real path components either way: concatenating the root onto an
   already-rooted path finds no dune-project on either side, both sides then
   answer None, and scoping silently switches off -- so borge docs/sexp.borg
   is told about pp/lisp/lib/ast.ml's definitions. *)
let test_rule_surface_drift_absolute_paths () =
  let dir = Filename.temp_file "borge_drift_abs_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  List.iter
    (fun sub -> Unix.mkdir (Filename.concat dir sub) 0o755)
    [ "a"; "b"; "a/docs"; "a/lib"; "b/lib" ];
  List.iter
    (fun path -> close_out (open_out (Filename.concat dir path)))
    [ "a/dune-project"; "b/dune-project"; "a/lib/demo.ml"; "b/lib/demo.ml" ];
  let abs = Filename.concat dir in
  let exports =
    fact "exports" (abs "a/docs/d.borg") (pos 1 1)
      [ atom "demo"; lst [ atom "a" ] ]
  in
  let vb name path =
    fact "value-binding" path (pos 1 1)
      [ atom name; lst [ atom "rec"; atom "false" ] ]
  in
  let ctx facts = { (ctx_of facts) with Borge_rules.Rules.root = dir } in
  let same =
    Borge_rules.Ocaml_rules.surface_drift
      (ctx [ exports; vb "a" (abs "a/lib/demo.ml") ])
  in
  Alcotest.(check int) "no drift inside one dune project" 0
    (List.length same);
  let cross =
    Borge_rules.Ocaml_rules.surface_drift
      (ctx
         [ exports; vb "a" (abs "a/lib/demo.ml"); vb "z" (abs "b/lib/demo.ml") ])
  in
  Alcotest.(check int) "a sibling project's demo.ml is not this section" 0
    (List.length cross);
  List.iter
    (fun path -> Sys.remove (Filename.concat dir path))
    [ "a/lib/demo.ml"; "b/lib/demo.ml" ];
  List.iter
    (fun path -> Sys.remove (Filename.concat dir path))
    [ "a/dune-project"; "b/dune-project" ];
  List.iter
    (fun sub -> Unix.rmdir (Filename.concat dir sub))
    [ "a/lib"; "b/lib"; "a/docs"; "a"; "b" ];
  Unix.rmdir dir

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

let test_sha256_vectors () =
  Alcotest.(check string) "empty"
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    (Util.Sha256.hex "");
  Alcotest.(check string) "abc"
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    (Util.Sha256.hex "abc");
  Alcotest.(check string) "two-block"
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    (Util.Sha256.hex
       "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")

let fact_string_meta key (f : Borge_facts.Facts.fact) =
  List.find_map
    (fun item ->
      match item with
      | Borge_lang.Ast.List
          (_, [ Borge_lang.Ast.Atom (_, k); Borge_lang.Ast.String (_, Borge_lang.Ast.Quoted q) ])
        when k = key -> Some q.q_content
      | _ -> None)
    f.payload

let leaf_hashes source =
  let file = Borge_lang.Parse.parse_file source in
  let facts = Borge_facts.Spec_facts.of_file ~path:"demo.borg" file in
  let leaf =
    List.find
      (fun (f : Borge_facts.Facts.fact) ->
        f.kind = "subsection"
        && fact_string_meta "path-segment" f = Some "alpha")
      facts
  in
  ( Option.value ~default:"" (fact_string_meta "node-sha256" leaf),
    Option.value ~default:"" (fact_string_meta "verify-sha256" leaf) )

let test_node_and_verify_hashes () =
  let base =
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   (doc "original requirement")
   (status planned)
   (execution (scope m1) (kind code))
   (verify (test "dune runtest"))))
 (section sibling
  (doc "sibling one")))|}
  in
  let sibling_and_status =
    {|(project demo
 (section alpha
  (status planned)
  ; a comment must not alter the hash
  (subsection leaf
   (doc "original requirement")
   (status implemented)
   (execution (scope m2) (kind test))
   (verify (test "dune runtest"))))
 (section sibling
  (doc "sibling edited")))|}
  in
  let verify_changed =
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   (doc "original requirement")
   (status planned)
   (execution (scope m1) (kind code))
   (verify (test "dune runtest --force")))))|}
  in
  let doc_changed =
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   (doc "updated requirement")
   (status planned)
   (execution (scope m1) (kind code))
   (verify (test "dune runtest")))))|}
  in
  let n0, v0 = leaf_hashes base in
  let n1, v1 = leaf_hashes sibling_and_status in
  let n2, v2 = leaf_hashes verify_changed in
  let n3, v3 = leaf_hashes doc_changed in
  Alcotest.(check int) "node hash is 64 hex" 64 (String.length n0);
  Alcotest.(check int) "verify hash is 64 hex" 64 (String.length v0);
  Alcotest.(check string) "sibling/status/execution/comment edit keeps node-sha256" n0 n1;
  Alcotest.(check string) "sibling/status/execution/comment edit keeps verify-sha256" v0 v1;
  Alcotest.(check string) "verify edit keeps node-sha256" n0 n2;
  Alcotest.(check bool) "verify edit changes verify-sha256" true (v0 <> v2);
  Alcotest.(check bool) "requirement edit changes node-sha256" true (n0 <> n3);
  Alcotest.(check string) "requirement edit keeps verify-sha256" v0 v3;
  let empty_verify =
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   (doc "original requirement")
   (status planned)
   (verify))))|}
  in
  let _ne, ve = leaf_hashes empty_verify in
  Alcotest.(check string) "empty (verify) produces empty verify-sha256" "" ve

let test_status_render_and_check () =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "borge-status-render-%d" (Unix.getpid ()))
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o755;
  let spec_path = Filename.concat dir "demo.borg" in
  let ev_path = Filename.concat dir "ev.json" in
  let src =
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   (status planned)
   (doc "do the thing")
   (execution (scope m1) (kind code))
   (verify (test "dune runtest")))
  (subsection gone
   (status deprecated)
   (doc "retired")
   (execution (scope m1) (kind code))
   (verify (test "dune runtest")))))
|}
  in
  Util.write_file spec_path src;
  let file_ast = Borge_lang.Parse.parse_file src in
  let facts = Borge_facts.Spec_facts.of_file ~path:spec_path file_ast in
  let leaf =
    List.find
      (fun (f : Borge_facts.Facts.fact) ->
        f.kind = "subsection"
        &&
        match f.payload with
        | Borge_lang.Ast.Atom (_, "leaf") :: _ -> true
        | _ -> false)
      facts
  in
  let nsha = Option.value ~default:"" (fact_string_meta "node-sha256" leaf) in
  let vsha = Option.value ~default:"" (fact_string_meta "verify-sha256" leaf) in
  let ev_json =
    Printf.sprintf
      {|{"nodes":{"alpha/leaf":{"node_sha256":"%s","verify_sha256":"%s","landed":true,"verified":true,"lease_live":false}}}|}
      nsha vsha
  in
  Util.write_file ev_path ev_json;
  (* --check detects stale stored=planned vs derived=verified *)
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ]
       ~evidence_path:(Some ev_path) ~check:true
   with
  | Error msg -> Alcotest.fail msg
  | Ok res ->
      Alcotest.(check int) "2 executable leaves" 2 res.checked_leaves;
      Alcotest.(check int) "1 stale diagnostic" 1 (List.length res.diagnostics));
  (* apply updates alpha/leaf to verified while preserving alpha/gone deprecated *)
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ]
       ~evidence_path:(Some ev_path) ~check:false
   with
  | Error msg -> Alcotest.fail msg
  | Ok res ->
      Alcotest.(check int) "no diagnostics after render" 0
        (List.length res.diagnostics);
      Alcotest.(check int) "1 file updated" 1 (List.length res.updated_files));
  (* --check is now clean and deprecated stayed deprecated *)
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ]
       ~evidence_path:(Some ev_path) ~check:true
   with
  | Error msg -> Alcotest.fail msg
  | Ok res ->
      Alcotest.(check int) "clean after render" 0 (List.length res.diagnostics));
  (* empty evidence map with --evidence FILE must flag implemented as stale (derived=planned) *)
  let empty_ev_path = Filename.concat dir "empty_ev.json" in
  Util.write_file empty_ev_path {|{"nodes":{}}|};
  Util.write_file spec_path
    {|(project demo
 (section alpha
  (status planned)
  (subsection leaf
   ; keep this comment inside leaf
   (doc "do the thing")
   (execution (scope m1) (kind code))
   (verify (test "dune runtest"))
   (status implemented))))
|};
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ]
       ~evidence_path:(Some empty_ev_path) ~check:true
   with
  | Error msg -> Alcotest.fail msg
  | Ok res ->
      Alcotest.(check int) "missing evidence flags implemented as stale" 1
        (List.length res.diagnostics));
  (* rendering preserves nested comment inside the subsection when status is last child *)
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ]
       ~evidence_path:(Some empty_ev_path) ~check:false
   with
  | Error msg -> Alcotest.fail msg
  | Ok _ ->
      let rendered = Util.read_file spec_path in
      let idx_comment =
        Str.search_forward (Str.regexp_string "; keep this comment inside leaf") rendered 0
      in
      let idx_status =
        Str.search_forward (Str.regexp_string "(status planned)") rendered idx_comment
      in
      Alcotest.(check bool) "comment stays before trailing status" true
        (idx_comment < idx_status));
  (* partial on executable leaf is refused when checking without evidence *)
  Util.write_file spec_path
    {|(project demo
 (section alpha
  (status planned)
  (subsection bad
   (status partial)
   (doc "x")
   (execution (scope m1) (kind code))
   (verify (test "ok")))))
|};
  (match
     Borge_facts.Status_render.run ~paths:[ spec_path ] ~evidence_path:None
       ~check:true
   with
  | Error msg -> Alcotest.fail msg
  | Ok res ->
      Alcotest.(check int) "partial refused" 1 (List.length res.diagnostics));
  Sys.remove spec_path;
  Sys.remove ev_path;
  Sys.remove empty_ev_path;
  Unix.rmdir dir

let test_walk_files_skips_claude_worktrees () =
  let root =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "borge-walk-%d" (Unix.getpid ()))
  in
  let mkdir_p p = if not (Sys.file_exists p) then Unix.mkdir p 0o755 in
  mkdir_p root;
  mkdir_p (Filename.concat root ".claude");
  mkdir_p (Filename.concat root "sub");
  let write p s = Util.write_file p s in
  let kept = Filename.concat (Filename.concat root "sub") "a.borg" in
  let skipped = Filename.concat (Filename.concat root ".claude") "b.borg" in
  write kept "(project a)\n";
  write skipped "(project b)\n";
  let found = Util.find_borg_files root in
  Sys.remove kept;
  Sys.remove skipped;
  Unix.rmdir (Filename.concat root ".claude");
  Unix.rmdir (Filename.concat root "sub");
  Unix.rmdir root;
  Alcotest.(check (list string)) "skips .claude" [ kept ] found

(* docs/cli.borg, absent-commands: the orchestration half is deleted, not
   hidden, and the CLI redirects every one of those names to the decision
   record instead of answering "unknown command". *)
let test_absent_commands () =
  let contract =
    [ "plan"; "make"; "execute"; "generate"; "review"; "commit"; "abort";
      "merge"; "merge-queue"; "inbox"; "issue"; "log"; "diff"; "undo" ]
  in
  Alcotest.(check (list string)) "contract list" contract Util.Absent.names;
  List.iter
    (fun name ->
      Alcotest.(check (option string))
        (Printf.sprintf "%s is absent by contract" name)
        (Some name)
        (Util.Absent.of_argv [| "borge"; name |]))
    contract;
  (* flags before the command word are cmdliner's; present commands pass
     through so cmdliner answers them. *)
  Alcotest.(check (option string)) "leading flag" None
    (Util.Absent.of_argv [| "borge"; "--version" |]);
  Alcotest.(check (option string)) "no command" None
    (Util.Absent.of_argv [| "borge" |]);
  Alcotest.(check (option string)) "ported command is not absent" None
    (Util.Absent.of_argv [| "borge"; "fmt"; "plan.borg" |]);
  Alcotest.(check (option string)) "absent name as an argument" None
    (Util.Absent.of_argv [| "borge"; "fmt"; "commit" |]);
  Alcotest.(check string) "decision record named"
    "../borge/docs/orchestration-deprecation.borg"
    Util.Absent.deprecation_doc

(* borge drift --modules / --docs select one drift class; passing neither
   or both selects the whole pack, so a filter never hides a rule from a
   run that asked for everything. *)
let test_drift_filters () =
  let rules = Borge_rules.Ocaml_rules.ocaml_rules in
  let ids rs = List.map (fun (r : Borge_rules.Rules.rule) -> r.id) rs in
  let select ~modules ~docs =
    ids (Borge_rules.Ocaml_rules.select_drift ~modules ~docs rules)
  in
  Alcotest.(check (list string)) "default runs all drift rules"
    (ids rules) (select ~modules:false ~docs:false);
  Alcotest.(check (list string)) "--modules and --docs run all drift rules"
    (ids rules) (select ~modules:true ~docs:true);
  Alcotest.(check (list string)) "--modules runs the module/surface rules"
    [ "module-has-spec"; "orphan-source"; "surface-drift" ]
    (select ~modules:true ~docs:false);
  Alcotest.(check (list string)) "--docs runs the doc rules"
    [ "export-has-doc" ] (select ~modules:false ~docs:true);
  Alcotest.(check bool) "every rule falls in exactly one class" true
    (List.sort compare (ids rules)
     = List.sort compare
         (Borge_rules.Ocaml_rules.module_rules @ Borge_rules.Ocaml_rules.doc_rules))

let test_drift_cli_flags () =
  let substring needle haystack =
    let n = String.length needle and h = String.length haystack in
    let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
    go 0
  in
  let exe = "../bin/borge.exe" in
  let run_cmd cmd =
    let ic = Unix.open_process_in cmd in
    let buf = Buffer.create 256 in
    (try
       while true do
         Buffer.add_string buf (input_line ic);
         Buffer.add_char buf '\n'
       done
     with End_of_file -> ());
    let st = Unix.close_process_in ic in
    (st, Buffer.contents buf)
  in
  let (st_help, help) = run_cmd (exe ^ " drift --help=plain") in
  Alcotest.(check bool) "borge drift --help=plain exits 0" true (st_help = Unix.WEXITED 0);
  List.iter
    (fun flag ->
      Alcotest.(check bool)
        (Printf.sprintf "borge drift --help=plain advertises %s" flag)
        true (substring flag help))
    [ "--modules"; "--docs" ];
  (* End-to-end fixture carrying BOTH a module-class issue (orphan-source)
     and a doc-class issue (export-has-doc) to prove CLI flags filter live. *)
  let dir = Filename.temp_file "borge_drift_cli_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write_file rel content =
    let p = Filename.concat dir rel in
    let oc = open_out p in
    output_string oc content;
    close_out oc
  in
  let rm_rf () =
    List.iter
      (fun rel ->
        let p = Filename.concat dir rel in
        if Sys.file_exists p then Sys.remove p)
      [ "dune-project"; "dune"; "foo.ml"; "foo.mli"; "orphan.ml"; "demo.borg" ];
    if Sys.file_exists dir then Unix.rmdir dir
  in
  Fun.protect ~finally:rm_rf (fun () ->
    write_file "dune-project" "(lang dune 3.0)\n(name demo)\n";
    write_file "dune" "(library (name demo) (modules foo))\n";
    write_file "foo.ml" "let f x = x\n";
    write_file "foo.mli" "val f : 'a -> 'a\n";
    write_file "orphan.ml" "let unused = 1\n";
    write_file "demo.borg"
      "(project demo\n (status in-progress)\n (convention ocaml-dune)\n (section core\n  (status in-progress)\n  (implements foo.ml)))\n";
    let (_, out_mod) = run_cmd (Printf.sprintf "%s drift --modules %s" exe dir) in
    Alcotest.(check bool) "--modules reports orphan-source" true (substring "[orphan-source]" out_mod);
    Alcotest.(check bool) "--modules omits export-has-doc" false (substring "[export-has-doc]" out_mod);
    let (_, out_doc) = run_cmd (Printf.sprintf "%s drift --docs %s" exe dir) in
    Alcotest.(check bool) "--docs reports export-has-doc" true (substring "[export-has-doc]" out_doc);
    Alcotest.(check bool) "--docs omits orphan-source" false (substring "[orphan-source]" out_doc);
    let (_, out_all) = run_cmd (Printf.sprintf "%s drift %s" exe dir) in
    Alcotest.(check bool) "default reports orphan-source" true (substring "[orphan-source]" out_all);
    Alcotest.(check bool) "default reports export-has-doc" true (substring "[export-has-doc]" out_all);
    let (_, out_both) = run_cmd (Printf.sprintf "%s drift --modules --docs %s" exe dir) in
    Alcotest.(check bool) "--modules --docs reports orphan-source" true (substring "[orphan-source]" out_both);
    Alcotest.(check bool) "--modules --docs reports export-has-doc" true (substring "[export-has-doc]" out_both))

let test_rule_project_has_readme () =
  let dir = Filename.temp_file "borge_readme_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let borg_path = Filename.concat dir "demo.borg" in
  let oc = open_out borg_path in
  output_string oc "(project demo (status planned) (no-inline))\n";
  close_out oc;
  let mk_ctx () =
    { Borge_rules.Rules.facts = []; borg_files = [ borg_path ];
      ocaml_files = []; root = dir }
  in
  let rules =
    Borge_rules.Rules.select ~only:"project-has-readme"
      Borge_rules.Spec_rules.spec_rules
  in
  let missing_issues = Borge_rules.Rules.run rules (mk_ctx ()) in
  Alcotest.(check int) "warns when README.md missing" 1 (List.length missing_issues);
  Alcotest.(check string) "severity warning" "warning"
    (Borge_rules.Rules.string_of_severity (List.hd missing_issues).severity);
  let readme_path = Filename.concat dir "README.md" in
  let rc = open_out readme_path in
  output_string rc "# Demo\n\nExplains the project.\n";
  close_out rc;
  let present_issues = Borge_rules.Rules.run rules (mk_ctx ()) in
  Alcotest.(check int) "clean when README.md present" 0 (List.length present_issues);
  Sys.remove readme_path;
  Sys.remove borg_path;
  Unix.rmdir dir

(* The pinned requirement spec.borge.docs.cli#readme asks for a public
   README that documents the command surface, the built-in rules, and the
   gate. This pins the prose that requirement names, so a future edit that
   drops a command from the README fails here rather than in review. *)
let substring needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let test_readme_documents_surface () =
  let path = Filename.concat (project_root ()) "README.md" in
  let text = read path in
  Alcotest.(check bool) "expanded beyond the stub"
    true (String.length text > 4000);
  List.iter
    (fun needle ->
      Alcotest.(check bool)
        (Printf.sprintf "README.md documents %s" needle)
        true
        (substring needle text))
    [ "parse"; "balance"; "facts"; "check"; "lint"; "drift"; "book";
      "stats"; "report"; "status"; "project-has-readme";
      "orphan-section"; "execution-contract"; "inline-tree-integrity";
      "comment-integrity"; "module-has-spec"; "surface-drift";
      "orphan-source"; "export-has-doc"; "scripts/check.sh"; ".borg" ]

(* The pinned requirement spec.borge.docs.porting#order/deferred says every
   deferral carries its gate: prose citing the doc and the rule pack that
   hold it. This pins each claim to its citation, so a deferral cannot drop
   its gate without failing here. *)
let test_deferred_gates () =
  let root = project_root () in
  let porting = read (Filename.concat root "docs/porting.borg") in
  List.iter
    (fun (doc, heading) ->
      Alcotest.(check bool)
        (Printf.sprintf "deferred cites %s" doc)
        true (substring doc porting);
      Alcotest.(check bool)
        (Printf.sprintf "%s declares %s" doc heading)
        true (substring heading (read (Filename.concat root doc))))
    [ ("docs/adapters.borg", "(section typedtree-layer");
      ("docs/adapters.borg", "(section other-languages");
      ("docs/rules.borg", "(section user-rules");
      ("docs/generation.borg", "(section admission-rules") ];
  Alcotest.(check bool) "typedtree layer is opt-in p1 depth"
    true
    (substring "All p0"
       (read (Filename.concat root "lib/rules/ocaml_rules.ml")));
  Alcotest.(check bool) "the order section is still in progress"
    true (substring "(section order\n  (status in-progress)" porting)

(* --- other-languages adapters (Go & Rust) --------------------------- *)

let assert_facts_parse_back facts =
  List.iter
    (fun f ->
      let line = Borge_facts.Facts.to_string f in
      match Borge_lang.Parse.parse_file (line ^ "\n") with
      | file_ast ->
          Alcotest.(check int)
            (Printf.sprintf "single fact form: %s" line)
            1 (List.length file_ast.top_level)
      | exception Borge_lang.Error.Parse_error e ->
          Alcotest.failf "unparseable fact %s: %s" line e.message)
    facts

let with_temp_dir prefix fn =
  let dir = Filename.temp_file prefix "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let rec rm_rf path =
    if Sys.file_exists path then
      if Sys.is_directory path then begin
        Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
        Unix.rmdir path
      end
      else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> fn dir)

let run_shell_cmd cmd =
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  let st = Unix.close_process_in ic in
  (st, Buffer.contents buf)

let test_go_facts_extraction () =
  (* Concatenated JSON objects (go list -json ./... shape) with go/types decls *)
  let sample_a =
    {|{
  "Dir": "pkg/api",
  "ImportPath": "example.com/demo/pkg/api",
  "Name": "api",
  "GoFiles": ["server.go", "handler.go"],
  "Imports": ["net/http", "context"],
  "Decls": [
    {"kind": "func", "name": "NewServer", "file": "server.go", "line": 12, "col": 0, "signature": "func(addr string) *Server"},
    {"kind": "method", "name": "Serve", "file": "server.go", "line": 20, "col": 0, "exported": true, "signature": "func(*Server) error"},
    {"kind": "struct", "name": "Server", "file": "server.go", "line": 8, "col": 0},
    {"kind": "const", "name": "defaultPort", "file": "handler.go", "line": 5, "col": 0}
  ]
}
{
  "Dir": "cmd/demo",
  "ImportPath": "example.com/demo/cmd/demo",
  "Name": "main",
  "GoFiles": ["main.go"],
  "Imports": ["example.com/demo/pkg/api"]
}|}
  in
  (* Same packages in reversed order, wrapped in {"packages": [...]} *)
  let sample_b =
    {|{"packages": [
  {
    "Dir": "cmd/demo",
    "ImportPath": "example.com/demo/cmd/demo",
    "Name": "main",
    "GoFiles": ["main.go"],
    "Imports": ["example.com/demo/pkg/api"]
  },
  {
    "Dir": "pkg/api",
    "ImportPath": "example.com/demo/pkg/api",
    "Name": "api",
    "GoFiles": ["handler.go", "server.go"],
    "Imports": ["context", "net/http"],
    "Decls": [
      {"kind": "const", "name": "defaultPort", "file": "handler.go", "line": 5, "col": 0},
      {"kind": "method", "name": "Serve", "file": "server.go", "line": 20, "col": 0, "exported": true, "signature": "func(*Server) error"},
      {"kind": "func", "name": "NewServer", "file": "server.go", "line": 12, "col": 0, "signature": "func(addr string) *Server"},
      {"kind": "struct", "name": "Server", "file": "server.go", "line": 8, "col": 0}
    ]
  }
]}|}
  in
  let facts_a = Borge_adapters.Go_facts.of_json_string ~path:"go-packages.json" sample_a in
  let facts_b = Borge_adapters.Go_facts.of_json_string ~path:"go-packages.json" sample_b in
  let rendered_a = List.map Borge_facts.Facts.to_string facts_a in
  let rendered_b = List.map Borge_facts.Facts.to_string facts_b in
  Alcotest.(check (list string)) "go facts are deterministic regardless of input order"
    rendered_a rendered_b;
  assert_facts_parse_back facts_a;
  let kinds = fact_kinds facts_a in
  List.iter
    (fun k -> Alcotest.(check bool) ("emits " ^ k) true (List.mem k kinds))
    [ "go-package"; "go-import"; "go-func"; "go-type"; "go-value" ];
  let joined = String.concat "\n" rendered_a in
  Alcotest.(check bool) "NewServer exported inferred true" true
    (substring "NewServer (exported true)" joined);
  Alcotest.(check bool) "defaultPort exported inferred false" true
    (substring "defaultPort (kind const) (exported false)" joined)

let test_go_sidecar_and_degradation () =
  with_temp_dir "borge_go_sidecar_" (fun dir ->
      let sidecar = Filename.concat dir "mock-go-sidecar.sh" in
      Util.write_file sidecar
        (Printf.sprintf
           "#!/bin/sh\ncat <<'EOF'\n{\"Dir\":\"%s/pkg\",\"ImportPath\":\"example.com/m/pkg\",\"Name\":\"pkg\",\"GoFiles\":[\"a.go\"],\"Decls\":[{\"kind\":\"func\",\"name\":\"Run\",\"file\":\"a.go\",\"line\":3,\"col\":0}]}\nEOF\n"
           dir);
      Unix.chmod sidecar 0o755;
      let facts = Borge_adapters.Go_facts.collect ~sidecar dir in
      Alcotest.(check int) "sidecar emits package + func" 2 (List.length facts);
      Alcotest.(check bool) "paths normalized relative to dir" true
        (List.exists
           (fun (f : Borge_facts.Facts.fact) -> f.kind = "go-func" && f.path = "pkg/a.go")
           facts);
      (* Failing sidecar degrades to zero facts *)
      let bad_sidecar = Filename.concat dir "fail-sidecar.sh" in
      Util.write_file bad_sidecar "#!/bin/sh\necho boom >&2\nexit 1\n";
      Unix.chmod bad_sidecar 0o755;
      Alcotest.(check int) "failing sidecar degrades to zero facts" 0
        (List.length (Borge_adapters.Go_facts.collect ~sidecar:bad_sidecar dir));
      (* Missing sidecar degrades to zero facts *)
      Alcotest.(check int) "missing sidecar degrades to zero facts" 0
        (List.length
           (Borge_adapters.Go_facts.collect ~sidecar:"/nonexistent/go-sidecar" dir));
      (* Corrupt or unrecognized JSON degrades to zero facts *)
      let go = Borge_adapters.Go_facts.adapter in
      List.iter
        (fun bad ->
          Alcotest.(check int) ("go degrades: " ^ bad) 0
            (List.length (Borge_adapters.Adapter.run go ~path:"bad.json" bad)))
        [ ""; "{not json"; "123"; {|{"unrelated": true}|} ])

(* Regression test: a sidecar that writes >100 KiB to stderr before writing
   JSON to stdout must not deadlock on a 64 KiB OS pipe buffer. *)
let test_sidecar_large_stderr_no_deadlock () =
  with_temp_dir "borge_sidecar_stderr_" (fun dir ->
      let sidecar = Filename.concat dir "noisy-go-sidecar.sh" in
      Util.write_file sidecar
        (Printf.sprintf
           "#!/bin/sh\nawk 'BEGIN { for (i = 0; i < 2048; i++) printf \"stderr-line-%%04d-xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\\n\", i }' >&2\ncat <<'EOF'\n{\"Dir\":\"%s/pkg\",\"ImportPath\":\"example.com/m/pkg\",\"Name\":\"pkg\",\"GoFiles\":[\"a.go\"],\"Decls\":[{\"kind\":\"func\",\"name\":\"Noisy\",\"file\":\"a.go\",\"line\":1,\"col\":0}]}\nEOF\n"
           dir);
      Unix.chmod sidecar 0o755;
      let facts = Borge_adapters.Go_facts.collect ~sidecar dir in
      Alcotest.(check int) "noisy sidecar completes and emits facts" 2
        (List.length facts))

let test_rust_facts_extraction () =
  let sample_a =
    {|{
  "root": "0:0:1",
  "format_version": 33,
  "crate_version": "0.2.0",
  "index": {
    "0:0:1": {
      "id": "0:0:1",
      "crate_id": 0,
      "name": "demo_crate",
      "span": {"filename": "src/lib.rs", "begin": [1, 0], "end": [40, 1]},
      "visibility": "public",
      "docs": "Demo crate docs",
      "inner": {"module": {"is_crate": true, "items": ["0:1:2", "0:1:3"]}}
    },
    "0:1:2": {
      "id": "0:1:2",
      "crate_id": 0,
      "name": "greet",
      "span": {"filename": "src/lib.rs", "begin": [5, 0], "end": [9, 1]},
      "visibility": "public",
      "docs": "Greets caller",
      "inner": {"function": {}}
    },
    "0:1:3": {
      "id": "0:1:3",
      "crate_id": 0,
      "name": "Config",
      "span": {"filename": "src/config.rs", "begin": [3, 0], "end": [10, 1]},
      "visibility": "crate",
      "docs": null,
      "inner": {"struct": {}}
    },
    "0:1:4": {
      "id": "0:1:4",
      "crate_id": 0,
      "name": "Runner",
      "span": {"filename": "src/lib.rs", "begin": [12, 0], "end": [18, 1]},
      "visibility": "public",
      "docs": "Trait doc",
      "inner": {"trait": {}}
    },
    "1:0:99": {
      "id": "1:0:99",
      "crate_id": 1,
      "name": "external_dep_fn",
      "span": {"filename": "dep/lib.rs", "begin": [1, 0], "end": [2, 1]},
      "visibility": "public",
      "docs": null,
      "inner": {"function": {}}
    }
  }
}|}
  in
  (* Reversed index order to prove determinism *)
  let sample_b =
    {|{
  "root": "0:0:1",
  "format_version": 33,
  "crate_version": "0.2.0",
  "index": {
    "0:1:4": {
      "id": "0:1:4",
      "crate_id": 0,
      "name": "Runner",
      "span": {"filename": "src/lib.rs", "begin": [12, 0], "end": [18, 1]},
      "visibility": "public",
      "docs": "Trait doc",
      "inner": {"trait": {}}
    },
    "0:1:3": {
      "id": "0:1:3",
      "crate_id": 0,
      "name": "Config",
      "span": {"filename": "src/config.rs", "begin": [3, 0], "end": [10, 1]},
      "visibility": "crate",
      "docs": null,
      "inner": {"struct": {}}
    },
    "0:1:2": {
      "id": "0:1:2",
      "crate_id": 0,
      "name": "greet",
      "span": {"filename": "src/lib.rs", "begin": [5, 0], "end": [9, 1]},
      "visibility": "public",
      "docs": "Greets caller",
      "inner": {"function": {}}
    },
    "0:0:1": {
      "id": "0:0:1",
      "crate_id": 0,
      "name": "demo_crate",
      "span": {"filename": "src/lib.rs", "begin": [1, 0], "end": [40, 1]},
      "visibility": "public",
      "docs": "Demo crate docs",
      "inner": {"module": {"is_crate": true, "items": ["0:1:2", "0:1:3"]}}
    }
  }
}|}
  in
  let facts_a = Borge_adapters.Rust_facts.of_json_string ~path:"demo.rustdoc.json" sample_a in
  let facts_b = Borge_adapters.Rust_facts.of_json_string ~path:"demo.rustdoc.json" sample_b in
  let rendered_a = List.map Borge_facts.Facts.to_string facts_a in
  let rendered_b = List.map Borge_facts.Facts.to_string facts_b in
  Alcotest.(check (list string)) "rust facts are deterministic regardless of index order"
    rendered_a rendered_b;
  assert_facts_parse_back facts_a;
  let kinds = fact_kinds facts_a in
  List.iter
    (fun k -> Alcotest.(check bool) ("emits " ^ k) true (List.mem k kinds))
    [ "rust-crate"; "rust-module"; "rust-fn"; "rust-struct"; "rust-trait" ];
  let joined = String.concat "\n" rendered_a in
  Alcotest.(check bool) "filters out external crate_id=1 items" false
    (substring "external_dep_fn" joined);
  Alcotest.(check bool) "records doc-exists false on undocumented struct" true
    (substring "Config (visibility crate) (doc-exists false)" joined)

let test_rust_sidecar_and_degradation () =
  with_temp_dir "borge_rust_sidecar_" (fun dir ->
      let target = Filename.concat dir "target" in
      let target_doc = Filename.concat target "doc" in
      Unix.mkdir target 0o755;
      Unix.mkdir target_doc 0o755;
      Util.write_file (Filename.concat target_doc "demo.json")
        {|{"root":0,"format_version":33,"index":{"0":{"id":0,"crate_id":0,"name":"demo","span":{"filename":"src/lib.rs","begin":[1,0],"end":[5,1]},"visibility":"public","docs":"hi","inner":{"module":{"is_crate":true}}}}}|};
      let facts = Borge_adapters.Rust_facts.collect dir in
      Alcotest.(check int) "target/doc json emits crate + module" 2 (List.length facts);
      (* Corrupt / missing / non-rustdoc inputs degrade to zero facts *)
      let rust = Borge_adapters.Rust_facts.adapter in
      List.iter
        (fun bad ->
          Alcotest.(check int) ("rust degrades: " ^ bad) 0
            (List.length (Borge_adapters.Adapter.run rust ~path:"bad.json" bad)))
        [ ""; "{bad"; "[]"; {|{"hello":"world"}|} ];
      Alcotest.(check int) "missing rust sidecar degrades cleanly" 0
        (List.length
           (Borge_adapters.Rust_facts.of_sidecar ~sidecar:"/nonexistent/rust-sidecar" dir)))

let test_other_languages_cli_facts () =
  let exe = "../bin/borge.exe" in
  with_temp_dir "borge_lang_cli_" (fun dir ->
      let go_dir = Filename.concat dir "go_proj" in
      let rs_dir = Filename.concat dir "rs_proj" in
      Unix.mkdir go_dir 0o755;
      Unix.mkdir rs_dir 0o755;
      Util.write_file (Filename.concat go_dir "demo.borg")
        "(project go-demo\n (status implemented)\n (convention go-modules)\n (no-inline)\n (section api (status implemented) (doc (|api|))))\n";
      Util.write_file (Filename.concat go_dir "go-packages.json")
        {|{"Dir":"pkg","ImportPath":"example.com/go-demo/pkg","Name":"pkg","GoFiles":["a.go"],"Decls":[{"kind":"func","name":"Ping","file":"a.go","line":4,"col":0}]}|};
      let st_go, out_go = run_shell_cmd (Printf.sprintf "%s facts %s" exe go_dir) in
      Alcotest.(check bool) "borge facts exits 0 on go-modules" true (st_go = Unix.WEXITED 0);
      Alcotest.(check bool) "emits go-package fact" true (substring "(go-package " out_go);
      Alcotest.(check bool) "emits go-func fact" true (substring "(go-func " out_go);
      let rs_target = Filename.concat rs_dir "target" in
      let rs_doc = Filename.concat rs_target "doc" in
      Unix.mkdir rs_target 0o755;
      Unix.mkdir rs_doc 0o755;
      Util.write_file (Filename.concat rs_dir "demo.borg")
        "(project rs-demo\n (status implemented)\n (convention rust-cargo)\n (no-inline)\n (section lib (status implemented) (doc (|lib|))))\n";
      Util.write_file (Filename.concat rs_doc "rs_demo.json")
        {|{"root":"0:0:1","format_version":33,"index":{"0:0:1":{"id":"0:0:1","crate_id":0,"name":"rs_demo","span":{"filename":"src/lib.rs","begin":[1,0],"end":[4,1]},"visibility":"public","docs":"crate","inner":{"module":{"is_crate":true}}},"0:1:2":{"id":"0:1:2","crate_id":0,"name":"compute","span":{"filename":"src/lib.rs","begin":[3,0],"end":[4,1]},"visibility":"public","docs":null,"inner":{"function":{}}}}}|};
      let st_rs, out_rs = run_shell_cmd (Printf.sprintf "%s facts %s" exe rs_dir) in
      Alcotest.(check bool) "borge facts exits 0 on rust-cargo" true (st_rs = Unix.WEXITED 0);
      Alcotest.(check bool) "emits rust-crate fact" true (substring "(rust-crate " out_rs);
      Alcotest.(check bool) "emits rust-fn fact" true (substring "(rust-fn " out_rs))

(* --- user-defined rules (docs/rules.borg, user-rules) --------------- *)

let test_user_rules_forbid_and_predicates () =
  let spec =
    {|(project demo
 (status implemented)
 (rule no-undocumented-sections
  (severity warning)
  (query (forbid section (where (has doc-exists false) (not (name exempt)))))
  (message "section {name} in {path} lacks doc ({kind})"))
 (rule no-obj-open
  (severity error)
  (query (forbid open (name Obj) (path-prefix "lib/") (path-suffix ".ml"))))
 (rule no-secret-payload
  (severity error)
  (query (forbid value-binding (and (has rec true) (payload-contains "secret"))))))
|}
  in
  let loaded = Borge_rules.User_rules.load_string ~path:"demo.borg" spec in
  Alcotest.(check int) "zero load diagnostics" 0 (List.length loaded.diagnostics);
  Alcotest.(check int) "three compiled rules" 3 (List.length loaded.rules);
  let facts =
    [
      fact "section" "docs/a.borg" (pos 4 1)
        [ atom "alpha"; lst [ atom "doc-exists"; atom "false" ] ];
      fact "section" "docs/a.borg" (pos 8 1)
        [ atom "exempt"; lst [ atom "doc-exists"; atom "false" ] ];
      fact "section" "docs/a.borg" (pos 12 1)
        [ atom "beta"; lst [ atom "doc-exists"; atom "true" ] ];
      fact "open" "lib/bad.ml" (pos 2 0) [ atom "Obj" ];
      fact "open" "test/ok.ml" (pos 2 0) [ atom "Obj" ];
      fact "value-binding" "lib/bad.ml" (pos 9 0)
        [ atom "secret_fn"; lst [ atom "rec"; atom "true" ] ];
    ]
  in
  let rules = Borge_rules.User_rules.to_rules loaded in
  let issues = Borge_rules.Rules.run rules (ctx_of facts) in
  let issues2 = Borge_rules.Rules.run rules (ctx_of facts) in
  Alcotest.(check (list string)) "deterministic issue ordering"
    (List.map Borge_rules.Rules.format_issue issues)
    (List.map Borge_rules.Rules.format_issue issues2);
  Alcotest.(check int) "three issues fired" 3 (List.length issues);
  let msgs = List.map (fun (i : Borge_rules.Rules.issue) -> i.message) issues in
  Alcotest.(check bool) "placeholder expansion in custom message" true
    (List.mem "section alpha in docs/a.borg lacks doc (section)" msgs);
  (* Passing case: clean facts yield zero issues *)
  let clean_facts =
    [
      fact "section" "docs/a.borg" (pos 12 1)
        [ atom "beta"; lst [ atom "doc-exists"; atom "true" ] ];
      fact "open" "lib/ok.ml" (pos 2 0) [ atom "Printf" ];
    ]
  in
  Alcotest.(check int) "clean facts produce zero issues" 0
    (List.length (Borge_rules.Rules.run rules (ctx_of clean_facts)))

let test_user_rules_require_count_and_combinators () =
  let spec =
    {|(project demo
 (status implemented)
 (rule need-convention
  (severity error)
  (query (require convention))
  (message "missing convention declaration"))
 (rule bounded-sections
  (severity warning)
  (query (count section (min 1) (max 2))))
 (rule exact-exports-or-convention
  (severity error)
  (query (or (count exports (eq 1)) (require convention (name go-modules)))))
 (rule combined-and
  (severity warning)
  (query (and (require section (has-key status)) (forbid section (has status deprecated))))))
|}
  in
  let loaded = Borge_rules.User_rules.load_string ~path:"demo.borg" spec in
  Alcotest.(check int) "zero load diagnostics" 0 (List.length loaded.diagnostics);
  let rules = Borge_rules.User_rules.to_rules loaded in
  (* Failing case: no convention, 3 sections (one deprecated), 0 exports *)
  let bad_facts =
    [
      fact "section" "a.borg" (pos 1 1) [ atom "s1"; lst [ atom "status"; atom "planned" ] ];
      fact "section" "a.borg" (pos 2 1) [ atom "s2"; lst [ atom "status"; atom "planned" ] ];
      fact "section" "a.borg" (pos 3 1) [ atom "s3"; lst [ atom "status"; atom "deprecated" ] ];
    ]
  in
  let bad_issues = Borge_rules.Rules.run rules (ctx_of bad_facts) in
  Alcotest.(check int) "all four rules fire" 4 (List.length bad_issues);
  (* Passing case: go-modules convention + 1 implemented section *)
  let good_facts =
    [
      fact "convention" "a.borg" (pos 2 1) [ atom "go-modules" ];
      fact "section" "a.borg" (pos 4 1) [ atom "s1"; lst [ atom "status"; atom "implemented" ] ];
    ]
  in
  Alcotest.(check int) "all four rules pass" 0
    (List.length (Borge_rules.Rules.run rules (ctx_of good_facts)))

let test_user_rules_p1_depth_gating () =
  let spec =
    {|(project demo
 (status implemented)
 (rule require-typed
  (severity error)
  (depth p1)
  (query (require typed-unit))))
|}
  in
  let loaded = Borge_rules.User_rules.load_string ~path:"demo.borg" spec in
  Alcotest.(check int) "zero diagnostics" 0 (List.length loaded.diagnostics);
  let rules = Borge_rules.User_rules.to_rules loaded in
  Alcotest.(check bool) "p1 user rule raises required_depth to P1" true
    (Borge_rules.Rules.required_depth rules = Borge_rules.Rules.P1);
  Alcotest.(check bool) "p1 user rule is not spec-only" false
    (Borge_rules.User_rules.is_spec_only (List.hd loaded.rules));
  let root = project_root () in
  let dir = if Util.find_cmt_files root <> [] then Some root else cmt_dir () in
  match dir with
  | None -> Alcotest.fail "no .cmt found for p1 user rule test"
  | Some d ->
      let typed =
        Borge_adapters.Typedtree_facts.collect ~depth:Borge_adapters.Adapter.Typed d
      in
      Alcotest.(check int) "p1 user rule passes when typed facts exist" 0
        (List.length (Borge_rules.Rules.run rules (ctx_of typed)));
      Alcotest.(check int) "p1 user rule fires when typed facts absent" 1
        (List.length (Borge_rules.Rules.run rules (ctx_of [])))

let test_user_rules_error_handling () =
  let malformed_spec =
    {|(project bad-rules
 (status implemented)
 (rule)
 (rule missing-sev (query (require section)))
 (rule bad-sev (severity critical) (query (require section)))
 (rule bad-depth (severity error) (depth p9) (query (require section)))
 (rule missing-query (severity error))
 (rule bad-op (severity error) (query (bogus section)))
 (rule bad-pred (severity error) (query (forbid section (unknown-pred x))))
 (rule bad-count-no-bound (severity error) (query (count section)))
 (rule bad-count-int (severity error) (query (count section (max nope))))
 (rule unknown-clause (severity error) (bogus 1) (query (require section)))
 (rule valid-one (severity warning) (query (require section)))
 (rule valid-one (severity warning) (query (require section)))
 (rule orphan-section (severity error) (query (require section))))
|}
  in
  let loaded =
    Borge_rules.User_rules.load_string ~reserved_ids:[ "orphan-section" ]
      ~path:"bad.borg" malformed_spec
  in
  Alcotest.(check int) "only the first valid-one compiles" 1 (List.length loaded.rules);
  Alcotest.(check int) "all 12 malformed/duplicate/colliding rules diagnosed" 12
    (List.length loaded.diagnostics);
  Alcotest.(check bool) "all diagnostics are Error severity under user-rules" true
    (List.for_all
       (fun (d : Borge_rules.Rules.issue) ->
         d.rule = "user-rules" && d.severity = Borge_rules.Rules.Error && d.path = "bad.borg")
       loaded.diagnostics)

let test_user_rules_cli_integration () =
  let exe = "../bin/borge.exe" in
  with_temp_dir "borge_user_rules_cli_" (fun dir ->
      Util.write_file (Filename.concat dir "README.md") "# Demo\n";
      Util.write_file (Filename.concat dir "dune-project") "(lang dune 3.0)\n(name demo)\n";
      Util.write_file (Filename.concat dir "dune") "(library (name demo) (modules foo))\n";
      Util.write_file (Filename.concat dir "foo.ml") "open Obj\nlet x = 1\n";
      Util.write_file (Filename.concat dir "demo.borg")
        {|(project demo
 (status implemented)
 (convention ocaml-dune)
 (no-inline)
 (section foo
  (status planned)
  (doc (|foo module|)))
 (rule forbid-planned
  (severity error)
  (query (forbid section (has status planned)))
  (message "section {name} must not stay planned"))
 (rule forbid-obj
  (severity error)
  (query (forbid open (name Obj)))
  (message "do not open Obj")))
|};
      (* check runs both spec and code user rules and exits 1 *)
      let st_check, out_check = run_shell_cmd (Printf.sprintf "%s check %s" exe dir) in
      Alcotest.(check bool) "check exits 1 on firing error user rules" true
        (st_check = Unix.WEXITED 1);
      Alcotest.(check bool) "check fires forbid-planned" true
        (substring "[forbid-planned]" out_check);
      Alcotest.(check bool) "check fires forbid-obj" true
        (substring "[forbid-obj]" out_check);
      (* lint runs spec-only user rule, not code user rule *)
      let st_lint, out_lint = run_shell_cmd (Printf.sprintf "%s lint %s" exe dir) in
      Alcotest.(check bool) "lint exits 1 on spec user rule" true
        (st_lint = Unix.WEXITED 1);
      Alcotest.(check bool) "lint fires forbid-planned" true
        (substring "[forbid-planned]" out_lint);
      Alcotest.(check bool) "lint omits code-only forbid-obj" false
        (substring "[forbid-obj]" out_lint);
      (* drift runs code user rule, not spec-only user rule *)
      let st_drift, out_drift = run_shell_cmd (Printf.sprintf "%s drift %s" exe dir) in
      Alcotest.(check bool) "drift exits 1 on code user rule" true
        (st_drift = Unix.WEXITED 1);
      Alcotest.(check bool) "drift fires forbid-obj" true
        (substring "[forbid-obj]" out_drift);
      Alcotest.(check bool) "drift omits spec-only forbid-planned" false
        (substring "[forbid-planned]" out_drift);
      (* --rule selects one user rule cleanly, --json parses cleanly *)
      let st_one, out_one =
        run_shell_cmd (Printf.sprintf "%s check --rule forbid-obj --json %s" exe dir)
      in
      Alcotest.(check bool) "check --rule forbid-obj exits 1" true (st_one = Unix.WEXITED 1);
      ignore (Yojson.Safe.from_string out_one);
      Alcotest.(check bool) "json includes forbid-obj" true (substring "forbid-obj" out_one);
      Alcotest.(check bool) "json excludes forbid-planned" false
        (substring "forbid-planned" out_one);
      (* Fix both violations -> check exits 0 *)
      Util.write_file (Filename.concat dir "foo.ml") "let x = 1\n";
      Util.write_file (Filename.concat dir "demo.borg")
        {|(project demo
 (status implemented)
 (convention ocaml-dune)
 (no-inline)
 (section foo
  (status implemented)
  (doc (|foo module|)))
 (rule forbid-planned
  (severity error)
  (query (forbid section (has status planned))))
 (rule forbid-obj
  (severity error)
  (query (forbid open (name Obj)))))
|};
      let st_ok, _ = run_shell_cmd (Printf.sprintf "%s check %s" exe dir) in
      Alcotest.(check bool) "check exits 0 when user rules pass" true (st_ok = Unix.WEXITED 0);
      (* Malformed user rule -> lint, check, and drift report [user-rules] error and exit 1 *)
      Util.write_file (Filename.concat dir "demo.borg")
        {|(project demo
 (status implemented)
 (no-inline)
 (section foo (status implemented) (doc (|foo|)))
 (rule broken (severity bogus) (query (require section))))
|};
      let st_bad, out_bad = run_shell_cmd (Printf.sprintf "%s lint %s" exe dir) in
      Alcotest.(check bool) "lint exits 1 on malformed user rule" true
        (st_bad = Unix.WEXITED 1);
      Alcotest.(check bool) "lint reports [user-rules] diagnostic" true
        (substring "[user-rules]" out_bad);
      let st_drift_bad, out_drift_bad =
        run_shell_cmd (Printf.sprintf "%s drift %s" exe dir)
      in
      Alcotest.(check bool) "drift exits 1 on malformed user rule" true
        (st_drift_bad = Unix.WEXITED 1);
      Alcotest.(check bool) "drift reports [user-rules] diagnostic" true
        (substring "[user-rules]" out_drift_bad);
      let st_drift_only, out_drift_only =
        run_shell_cmd (Printf.sprintf "%s drift --rule user-rules %s" exe dir)
      in
      Alcotest.(check bool) "drift --rule user-rules exits 1 on malformed user rule" true
        (st_drift_only = Unix.WEXITED 1);
      Alcotest.(check bool) "drift --rule user-rules reports [user-rules]" true
        (substring "[user-rules]" out_drift_only))

(* Regression test: non-book .borg files such as ocotillo/drift/ocotillo.borg
   with top-level (rule-pack ...) forms (or nested metadata forms) must not be
   parsed as project user rules. *)
let test_user_rules_ignores_non_book_forms () =
  let rule_pack_src =
    {|(rule-pack ocotillo
 (doc (|data, not a borge book|))
 (no-inline)
 (rule
  (id ocotillo.unresolved)
  (severity error)
  (query (pending (needs-fact ocotillo.ref) (reason "proposal")))))
|}
  in
  let loaded_pack =
    Borge_rules.User_rules.load_string ~path:"drift/ocotillo.borg" rule_pack_src
  in
  Alcotest.(check int) "rule-pack emits 0 user rules" 0
    (List.length loaded_pack.rules);
  Alcotest.(check int) "rule-pack emits 0 user-rule diagnostics" 0
    (List.length loaded_pack.diagnostics);
  let nested_book =
    {|(project demo
 (status implemented)
 (metadata (rule (id ignored-in-metadata)))
 (section s
  (status implemented)
  (rule in-section
   (severity warning)
   (query (require section)))))
|}
  in
  let loaded_book =
    Borge_rules.User_rules.load_string ~path:"demo.borg" nested_book
  in
  Alcotest.(check int) "section-scoped rule loads, metadata ignored" 1
    (List.length loaded_book.rules);
  Alcotest.(check int) "zero diagnostics on book with metadata rule" 0
    (List.length loaded_book.diagnostics)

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
          Alcotest.test_case "absolute inline paths" `Quick
            test_inline_fact_preserves_absolute_parent;
          Alcotest.test_case "deterministic" `Quick test_facts_deterministic;
          Alcotest.test_case "facts parse back" `Quick test_facts_parse_back;
          Alcotest.test_case "store queries" `Quick test_facts_store;
          Alcotest.test_case "nested execution facts" `Quick test_execution_facts;
          Alcotest.test_case "sha256 vectors" `Quick test_sha256_vectors;
          Alcotest.test_case "node and verify hashes" `Quick test_node_and_verify_hashes;
          Alcotest.test_case "status render and check" `Quick test_status_render_and_check;
          Alcotest.test_case "walk_files skips .claude" `Quick
            test_walk_files_skips_claude_worktrees ] );
      ( "ocaml",
        [ Alcotest.test_case "parsetree facts" `Quick test_ocaml_facts;
          Alcotest.test_case "interface facts" `Quick test_ocaml_interface_facts ] );
      ("dune", [ Alcotest.test_case "stanza facts" `Quick test_dune_facts ]);
      ( "adapters",
        [ Alcotest.test_case "contract: predicate, extractor, depth" `Quick
            test_adapter_contract;
          Alcotest.test_case "failure degrades to zero facts" `Quick
            test_adapter_degrades;
          Alcotest.test_case "p1 typedtree gating" `Quick
            test_typedtree_gating;
          Alcotest.test_case "rule depth requirement" `Quick
            test_rule_depth_requirement;
          Alcotest.test_case "go facts extraction and determinism" `Quick
            test_go_facts_extraction;
          Alcotest.test_case "go sidecar and degradation" `Quick
            test_go_sidecar_and_degradation;
          Alcotest.test_case "sidecar >100 KiB stderr does not deadlock" `Quick
            test_sidecar_large_stderr_no_deadlock;
          Alcotest.test_case "rust facts extraction and determinism" `Quick
            test_rust_facts_extraction;
          Alcotest.test_case "rust sidecar and degradation" `Quick
            test_rust_sidecar_and_degradation;
          Alcotest.test_case "other-languages CLI facts" `Quick
            test_other_languages_cli_facts ] );
      ( "rules",
        [ Alcotest.test_case "orphan-section" `Quick test_rule_orphan_section;
          Alcotest.test_case "orphan-section inherits project status" `Quick
            test_rule_orphan_section_inherits_project_status;
          Alcotest.test_case "module-has-spec" `Quick test_rule_module_has_spec;
          Alcotest.test_case "surface-drift" `Quick test_rule_surface_drift;
          Alcotest.test_case "surface-drift is dune-project scoped" `Quick
            test_rule_surface_drift_scoped_to_dune_project;
          Alcotest.test_case "surface-drift scopes absolute fact paths" `Quick
            test_rule_surface_drift_absolute_paths;
          Alcotest.test_case "orphan-source" `Quick test_rule_orphan_source;
          Alcotest.test_case "orphan-source include_subdirs" `Quick
            test_rule_orphan_source_include_subdirs;
          Alcotest.test_case "execution-contract ancestry is file-local" `Quick
            test_execution_contract_scopes_ancestry_to_each_file;
          Alcotest.test_case "execution-contract rejects aggregate" `Quick
            test_execution_contract_rejects_aggregate;
          Alcotest.test_case "execution-contract requires scope and verify" `Quick
            test_execution_contract_rejects_missing_scope_and_verify;
          Alcotest.test_case "execution-contract rejects empty verify" `Quick
            test_execution_contract_rejects_empty_verify;
          Alcotest.test_case "execution-contract rejects bad kind" `Quick
            test_execution_contract_rejects_bad_kind;
          Alcotest.test_case "execution-contract rejects duplicate declarations" `Quick
            test_execution_contract_rejects_duplicate_declarations;
          Alcotest.test_case "execution-contract rejects duplicate dependencies" `Quick
            test_execution_contract_rejects_duplicate_dependencies;
          Alcotest.test_case "comment-integrity" `Quick test_rule_comment_integrity;
          Alcotest.test_case "project-has-readme" `Quick test_rule_project_has_readme;
          Alcotest.test_case "drift --modules/--docs filters" `Quick
            test_drift_filters;
          Alcotest.test_case "drift --modules/--docs CLI" `Quick
            test_drift_cli_flags;
          Alcotest.test_case "user rules: forbid and predicates" `Quick
            test_user_rules_forbid_and_predicates;
          Alcotest.test_case "user rules: require, count, combinators" `Quick
            test_user_rules_require_count_and_combinators;
          Alcotest.test_case "user rules: p1 depth gating" `Quick
            test_user_rules_p1_depth_gating;
          Alcotest.test_case "user rules: malformed rule error handling" `Quick
            test_user_rules_error_handling;
          Alcotest.test_case "user rules: ignores non-book forms" `Quick
            test_user_rules_ignores_non_book_forms;
          Alcotest.test_case "user rules: CLI check/lint/drift/json" `Quick
            test_user_rules_cli_integration ] );
        ( "cli",
          [ Alcotest.test_case "count sections" `Quick test_count_sections;
            Alcotest.test_case "json stable" `Quick test_json_stable;
            Alcotest.test_case "absent commands" `Quick test_absent_commands;
            Alcotest.test_case "version matches dune-project" `Quick
              test_version_matches_dune_project;
            Alcotest.test_case "readme documents surface" `Quick
              test_readme_documents_surface ] );
        ( "docs",
          [ Alcotest.test_case "deferred gates" `Quick test_deferred_gates ] ) ]
