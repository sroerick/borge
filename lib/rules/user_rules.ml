(** User-defined rules (docs/rules.borg, user-rules).

    Project-local [(rule ID (severity error|warning) [(depth p0|p1)]
    (query EXPR) [(message "...")] [(doc ...)])] stanzas live in the
    project's own [.borg] spec files and compile to the exact same
    [Rules.rule] interface as built-in rules.

    Malformed stanzas never crash the pipeline; they produce deterministic
    error-severity diagnostics under rule id ["user-rules"]. *)

open Borge_lang
open Borge_facts

type pred =
  | Has of string * string
  | Has_key of string
  | Name of string
  | Payload_contains of string
  | Path_prefix of string
  | Path_suffix of string
  | Path_contains of string
  | Not of pred
  | And of pred list
  | Or of pred list

type bound =
  | Min of int
  | Max of int
  | Eq of int

type query =
  | Forbid of { kind : string; preds : pred list }
  | Require of { kind : string; preds : pred list }
  | Count of { kind : string; preds : pred list; bounds : bound list }
  | Q_and of query list
  | Q_or of query list

type spec_rule = {
  id : string;
  severity : Rules.severity;
  depth : Rules.depth;
  query : query;
  message : string option;
  source_path : string;
  source_pos : Ast.pos;
  rule : Rules.rule;
}

type load_result = {
  rules : spec_rule list;
  diagnostics : Rules.issue list;
}

(* --- helpers --------------------------------------------------------- *)

let sv_content = function
  | Ast.Quoted q -> q.q_content
  | Ast.Verbatim v -> v.v_content

let atom_or_string_of = function
  | Ast.Atom (_, s) -> Some s
  | Ast.String (_, sv) -> Some (sv_content sv)
  | _ -> None

let string_contains needle haystack =
  let n = String.length needle and h = String.length haystack in
  if n = 0 then true
  else
    let rec go i =
      i + n <= h && (String.sub haystack i n = needle || go (i + 1))
    in
    go 0

let starts_with ~prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix

let ends_with ~suffix s =
  let n = String.length suffix and h = String.length s in
  h >= n && String.sub s (h - n) n = suffix

let replace_all ~needle ~replacement s =
  let n = String.length needle and h = String.length s in
  if n = 0 then s
  else
    let buf = Buffer.create h in
    let rec go i =
      if i + n <= h && String.sub s i n = needle then begin
        Buffer.add_string buf replacement;
        go (i + n)
      end
      else if i < h then begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

let render_message ~kind ~path ~name = function
  | Some tmpl ->
      tmpl
      |> replace_all ~needle:"{kind}" ~replacement:kind
      |> replace_all ~needle:"{path}" ~replacement:path
      |> replace_all ~needle:"{name}" ~replacement:name
  | None -> ""

(* --- fact predicate evaluation -------------------------------------- *)

let fact_first_name (f : Facts.fact) =
  List.find_map atom_or_string_of f.payload

let fact_has_key key (f : Facts.fact) =
  List.exists
    (function
      | Ast.List (_, Ast.Atom (_, k) :: _) -> k = key
      | _ -> false)
    f.payload

let fact_has_kv key value (f : Facts.fact) =
  List.exists
    (function
      | Ast.List (_, Ast.Atom (_, k) :: rest) when k = key ->
          List.exists (fun item -> atom_or_string_of item = Some value) rest
      | _ -> false)
    f.payload

let fact_payload_text (f : Facts.fact) =
  String.concat " " (List.map Facts.compact f.payload)

let rec eval_pred (f : Facts.fact) = function
  | Has (k, v) -> fact_has_kv k v f
  | Has_key k -> fact_has_key k f
  | Name expected -> fact_first_name f = Some expected
  | Payload_contains sub -> string_contains sub (fact_payload_text f)
  | Path_prefix pre -> starts_with ~prefix:pre f.path
  | Path_suffix suf -> ends_with ~suffix:suf f.path
  | Path_contains sub -> string_contains sub f.path
  | Not p -> not (eval_pred f p)
  | And ps -> List.for_all (eval_pred f) ps
  | Or ps -> List.exists (eval_pred f) ps

let matches_fact kind preds (f : Facts.fact) =
  f.kind = kind && List.for_all (eval_pred f) preds

let bound_satisfied n = function
  | Min m -> n >= m
  | Max m -> n <= m
  | Eq m -> n = m

let string_of_bound = function
  | Min m -> Printf.sprintf "min %d" m
  | Max m -> Printf.sprintf "max %d" m
  | Eq m -> Printf.sprintf "eq %d" m

let rec eval_query ~rule_id ~severity ~source_path ~source_pos ~message
    (ctx : Rules.context) = function
  | Forbid { kind; preds } ->
      ctx.facts
      |> List.filter (matches_fact kind preds)
      |> List.map (fun (f : Facts.fact) ->
             let name = Option.value ~default:"" (fact_first_name f) in
             let msg =
               match message with
               | Some _ -> render_message ~kind ~path:f.path ~name message
               | None ->
                   if name = "" then
                     Printf.sprintf "forbidden %s fact matched" kind
                   else
                     Printf.sprintf "forbidden %s fact (%s) matched" kind name
             in
             Rules.issue ~pos:f.pos ~rule:rule_id ~severity ~path:f.path msg)
  | Require { kind; preds } ->
      if List.exists (matches_fact kind preds) ctx.facts then []
      else
        let msg =
          match message with
          | Some _ -> render_message ~kind ~path:source_path ~name:"" message
          | None -> Printf.sprintf "required %s fact not found" kind
        in
        [ Rules.issue ~pos:source_pos ~rule:rule_id ~severity ~path:source_path msg ]
  | Count { kind; preds; bounds } ->
      let n =
        List.length (List.filter (matches_fact kind preds) ctx.facts)
      in
      let failed = List.filter (fun b -> not (bound_satisfied n b)) bounds in
      if failed = [] then []
      else
        let msg =
          match message with
          | Some _ -> render_message ~kind ~path:source_path ~name:"" message
          | None ->
              let desc =
                String.concat ", " (List.map string_of_bound failed)
              in
              Printf.sprintf "%s fact count %d violates (%s)" kind n desc
        in
        [ Rules.issue ~pos:source_pos ~rule:rule_id ~severity ~path:source_path msg ]
  | Q_and qs ->
      List.concat_map
        (eval_query ~rule_id ~severity ~source_path ~source_pos ~message ctx)
        qs
  | Q_or qs ->
      let results =
        List.map
          (eval_query ~rule_id ~severity ~source_path ~source_pos ~message ctx)
          qs
      in
      if List.exists (fun xs -> xs = []) results then []
      else
        match List.find_opt (fun xs -> xs <> []) results with
        | Some first -> first
        | None -> []

(* --- parsing --------------------------------------------------------- *)

let parse_nonneg_int label = function
  | Ast.Atom (_, s) -> (
      match int_of_string_opt s with
      | Some n when n >= 0 -> Ok n
      | _ -> Error (Printf.sprintf "%s expects a non-negative integer, got %S" label s))
  | _ -> Error (Printf.sprintf "%s expects a non-negative integer" label)

let rec parse_pred = function
  | Ast.List (_, [ Ast.Atom (_, "has"); k; v ]) -> (
      match (atom_or_string_of k, atom_or_string_of v) with
      | Some key, Some value -> Ok (Has (key, value))
      | _ -> Error "(has KEY VALUE) expects atom or string arguments")
  | Ast.List (_, [ Ast.Atom (_, "has-key"); k ]) -> (
      match atom_or_string_of k with
      | Some key -> Ok (Has_key key)
      | None -> Error "(has-key KEY) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, ("name" | "atom")); v ]) -> (
      match atom_or_string_of v with
      | Some value -> Ok (Name value)
      | None -> Error "(name VALUE) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, ("payload-contains" | "contains")); v ]) -> (
      match atom_or_string_of v with
      | Some sub -> Ok (Payload_contains sub)
      | None -> Error "(payload-contains SUBSTR) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, "path-prefix"); v ]) -> (
      match atom_or_string_of v with
      | Some pre -> Ok (Path_prefix pre)
      | None -> Error "(path-prefix PREFIX) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, "path-suffix"); v ]) -> (
      match atom_or_string_of v with
      | Some suf -> Ok (Path_suffix suf)
      | None -> Error "(path-suffix SUFFIX) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, "path-contains"); v ]) -> (
      match atom_or_string_of v with
      | Some sub -> Ok (Path_contains sub)
      | None -> Error "(path-contains SUBSTR) expects an atom or string")
  | Ast.List (_, [ Ast.Atom (_, "not"); inner ]) -> (
      match parse_pred inner with
      | Ok p -> Ok (Not p)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, "and") :: ((_ :: _) as xs)) -> (
      match parse_preds xs with
      | Ok ps -> Ok (And ps)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, "or") :: ((_ :: _) as xs)) -> (
      match parse_preds xs with
      | Ok ps -> Ok (Or ps)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, "where") :: ((_ :: _) as xs)) -> (
      match parse_preds xs with
      | Ok [ p ] -> Ok p
      | Ok ps -> Ok (And ps)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, op) :: _) ->
      Error (Printf.sprintf "malformed or unknown predicate (%s ...)" op)
  | _ -> Error "predicate must be a list form"

and parse_preds xs =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest -> (
        match parse_pred x with
        | Ok p -> go (p :: acc) rest
        | Error _ as e -> e)
  in
  go [] xs

let parse_count_clauses xs =
  let rec go preds bounds = function
    | [] ->
        if bounds = [] then
          Error "count query requires at least one bound: (min N), (max N), or (eq N)"
        else Ok (List.rev preds, List.rev bounds)
    | Ast.List (_, [ Ast.Atom (_, "min"); v ]) :: rest -> (
        match parse_nonneg_int "min" v with
        | Ok n -> go preds (Min n :: bounds) rest
        | Error _ as e -> e)
    | Ast.List (_, [ Ast.Atom (_, "max"); v ]) :: rest -> (
        match parse_nonneg_int "max" v with
        | Ok n -> go preds (Max n :: bounds) rest
        | Error _ as e -> e)
    | Ast.List (_, [ Ast.Atom (_, "eq"); v ]) :: rest -> (
        match parse_nonneg_int "eq" v with
        | Ok n -> go preds (Eq n :: bounds) rest
        | Error _ as e -> e)
    | item :: rest -> (
        match parse_pred item with
        | Ok p -> go (p :: preds) bounds rest
        | Error _ as e -> e)
  in
  go [] [] xs

let rec parse_query = function
  | Ast.List (_, Ast.Atom (_, "forbid") :: kind_node :: rest) -> (
      match atom_or_string_of kind_node with
      | Some kind when kind <> "" -> (
          match parse_preds rest with
          | Ok preds -> Ok (Forbid { kind; preds })
          | Error _ as e -> e)
      | _ -> Error "forbid query requires a non-empty fact kind")
  | Ast.List (_, Ast.Atom (_, "require") :: kind_node :: rest) -> (
      match atom_or_string_of kind_node with
      | Some kind when kind <> "" -> (
          match parse_preds rest with
          | Ok preds -> Ok (Require { kind; preds })
          | Error _ as e -> e)
      | _ -> Error "require query requires a non-empty fact kind")
  | Ast.List (_, Ast.Atom (_, "count") :: kind_node :: rest) -> (
      match atom_or_string_of kind_node with
      | Some kind when kind <> "" -> (
          match parse_count_clauses rest with
          | Ok (preds, bounds) -> Ok (Count { kind; preds; bounds })
          | Error _ as e -> e)
      | _ -> Error "count query requires a non-empty fact kind")
  | Ast.List (_, Ast.Atom (_, "and") :: ((_ :: _) as qs)) -> (
      match parse_queries qs with
      | Ok parsed -> Ok (Q_and parsed)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, "or") :: ((_ :: _) as qs)) -> (
      match parse_queries qs with
      | Ok parsed -> Ok (Q_or parsed)
      | Error _ as e -> e)
  | Ast.List (_, Ast.Atom (_, op) :: _) ->
      Error (Printf.sprintf "unknown or malformed query operator %S" op)
  | _ -> Error "query expression must be a list form (forbid|require|count|and|or ...)"

and parse_queries xs =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | q :: rest -> (
        match parse_query q with
        | Ok parsed -> go (parsed :: acc) rest
        | Error _ as e -> e)
  in
  go [] xs

let parse_severity = function
  | [ Ast.Atom (_, "error") ] -> Ok Rules.Error
  | [ Ast.Atom (_, "warning") ] -> Ok Rules.Warning
  | _ -> Error "(severity ...) must be error or warning"

let parse_depth = function
  | [ Ast.Atom (_, "p0") ] -> Ok Rules.P0
  | [ Ast.Atom (_, "p1") ] -> Ok Rules.P1
  | _ -> Error "(depth ...) must be p0 or p1"

let parse_rule_stanza ~path (sexp : Ast.sexp) =
  let pos = Ast.start_pos_of sexp in
  let fail msg =
    Error (Rules.issue ~pos ~rule:"user-rules" ~severity:Rules.Error ~path msg)
  in
  match sexp with
  | Ast.List (_, Ast.Atom (_, "rule") :: Ast.Atom (_, id) :: clauses)
    when id <> "" ->
      let severity = ref None in
      let depth = ref None in
      let query = ref None in
      let message = ref None in
      let err = ref None in
      let set_err msg = if !err = None then err := Some msg in
      List.iter
        (fun clause ->
          if !err = None then
            match clause with
            | Ast.List (_, Ast.Atom (_, "severity") :: args) -> (
                if !severity <> None then
                  set_err (Printf.sprintf "rule %s has duplicate (severity ...)" id)
                else
                  match parse_severity args with
                  | Ok s -> severity := Some s
                  | Error m -> set_err (Printf.sprintf "rule %s: %s" id m))
            | Ast.List (_, Ast.Atom (_, "depth") :: args) -> (
                if !depth <> None then
                  set_err (Printf.sprintf "rule %s has duplicate (depth ...)" id)
                else
                  match parse_depth args with
                  | Ok d -> depth := Some d
                  | Error m -> set_err (Printf.sprintf "rule %s: %s" id m))
            | Ast.List (_, Ast.Atom (_, "query") :: [ q_sexp ]) -> (
                if !query <> None then
                  set_err (Printf.sprintf "rule %s has duplicate (query ...)" id)
                else
                  match parse_query q_sexp with
                  | Ok q -> query := Some q
                  | Error m -> set_err (Printf.sprintf "rule %s: %s" id m))
            | Ast.List (_, Ast.Atom (_, "query") :: _) ->
                set_err
                  (Printf.sprintf "rule %s: (query ...) expects exactly one query expression" id)
            | Ast.List (_, Ast.Atom (_, "message") :: [ Ast.String (_, sv) ]) -> (
                if !message <> None then
                  set_err (Printf.sprintf "rule %s has duplicate (message ...)" id)
                else message := Some (sv_content sv))
            | Ast.List (_, Ast.Atom (_, "message") :: _) ->
                set_err
                  (Printf.sprintf "rule %s: (message ...) expects a single string" id)
            | Ast.List (_, Ast.Atom (_, "doc") :: _) -> ()
            | Ast.List (_, Ast.Atom (_, k) :: _) ->
                set_err (Printf.sprintf "rule %s: unknown clause (%s ...)" id k)
            | _ ->
                set_err (Printf.sprintf "rule %s: malformed clause inside (rule ...)" id))
        clauses;
      (match !err with
      | Some msg -> fail msg
      | None -> (
          match (!severity, !query) with
          | None, _ ->
              fail (Printf.sprintf "rule %s is missing required (severity error|warning)" id)
          | _, None ->
              fail (Printf.sprintf "rule %s is missing required (query ...)" id)
          | Some sev, Some q ->
              let d = Option.value ~default:Rules.P0 !depth in
              let msg = !message in
              let compiled : Rules.rule =
                {
                  id;
                  severity = sev;
                  depth = d;
                  run =
                    (fun ctx ->
                      eval_query ~rule_id:id ~severity:sev ~source_path:path
                        ~source_pos:pos ~message:msg ctx q);
                }
              in
              Ok
                {
                  id;
                  severity = sev;
                  depth = d;
                  query = q;
                  message = msg;
                  source_path = path;
                  source_pos = pos;
                  rule = compiled;
                }))
  | Ast.List (_, Ast.Atom (_, "rule") :: _) ->
      fail "malformed (rule ...) stanza: missing rule id atom"
  | _ -> fail "expected (rule ID ...) stanza"

(* --- classification & loading --------------------------------------- *)

let spec_fact_kinds =
  [ "section"; "subsection"; "status-value"; "convention"; "inline-edge";
    "exports"; "comment" ]

let rec query_kinds = function
  | Forbid { kind; _ } | Require { kind; _ } | Count { kind; _ } -> [ kind ]
  | Q_and qs | Q_or qs -> List.concat_map query_kinds qs

(** True iff the user rule only reads p0 spec facts (so it belongs to [lint]
    as well as [check]). *)
let is_spec_only (sr : spec_rule) =
  sr.depth = Rules.P0
  && List.for_all (fun k -> List.mem k spec_fact_kinds) (query_kinds sr.query)

let deduplicate ~reserved_ids rules diagnostics =
  let seen = Hashtbl.create 16 in
  let reserved = Hashtbl.create 16 in
  List.iter (fun id -> Hashtbl.replace reserved id ()) reserved_ids;
  let kept = ref [] in
  let diags = ref diagnostics in
  List.iter
    (fun (sr : spec_rule) ->
      if Hashtbl.mem reserved sr.id then
        diags :=
          Rules.issue ~pos:sr.source_pos ~rule:"user-rules" ~severity:Rules.Error
            ~path:sr.source_path
            (Printf.sprintf "user rule id %S collides with a built-in rule" sr.id)
          :: !diags
      else if Hashtbl.mem seen sr.id then
        diags :=
          Rules.issue ~pos:sr.source_pos ~rule:"user-rules" ~severity:Rules.Error
            ~path:sr.source_path
            (Printf.sprintf "duplicate user rule id %S" sr.id)
          :: !diags
      else begin
        Hashtbl.replace seen sr.id ();
        kept := sr :: !kept
      end)
    rules;
  {
    rules = List.rev !kept;
    diagnostics = List.sort Rules.compare_issue !diags;
  }

(** Extract all [(rule ...)] stanzas directly inside [(project ...)],
    [(section ...)], and [(subsection ...)] containers of a parsed [.borg]
    book. Non-book top-level forms (such as [(rule-pack ...)]) and arbitrary
    metadata subtrees are skipped, and matched [(rule ...)] forms are never
    recursed into. *)
let load_file ?(reserved_ids = []) ~path (file : Ast.file) =
  let rules = ref [] in
  let diags = ref [] in
  let rec walk_container children =
    List.iter
      (fun child ->
        match child with
        | Ast.List (_, Ast.Atom (_, "rule") :: _) -> (
            match parse_rule_stanza ~path child with
            | Ok sr -> rules := sr :: !rules
            | Error diag -> diags := diag :: !diags)
        | Ast.List (_, Ast.Atom (_, ("section" | "subsection")) :: sub) ->
            walk_container sub
        | _ -> ())
      children
  in
  List.iter
    (fun (swc : Ast.sexp_with_comments) ->
      match swc.node with
      | Ast.List (_, Ast.Atom (_, "project") :: children) ->
          walk_container children
      | _ -> ())
    file.top_level;
  deduplicate ~reserved_ids (List.rev !rules) (List.rev !diags)

(** Parse a [.borg] string and extract all [(rule ...)] stanzas. *)
let load_string ?(reserved_ids = []) ~path src =
  match Parse.parse_file src with
  | file -> load_file ~reserved_ids ~path file
  | exception Error.Parse_error e ->
      let pos = { Ast.line = e.line; col = e.column; offset = 0 } in
      {
        rules = [];
        diagnostics =
          [ Rules.issue ~pos ~rule:"user-rules" ~severity:Rules.Error ~path
              (Printf.sprintf "parse error while loading user rules: %s" e.message) ];
      }

(** Discover and load all project-local [(rule ...)] stanzas under [dir] in
    sorted path order. *)
let load_dir ?(reserved_ids = []) dir =
  let all_rules = ref [] in
  let all_diags = ref [] in
  Util.find_borg_files dir
  |> List.iter (fun path ->
         match Util.read_file path with
         | src ->
             let loaded = load_string ~reserved_ids:[] ~path src in
             all_rules := !all_rules @ loaded.rules;
             all_diags := !all_diags @ loaded.diagnostics
         | exception exn ->
             all_diags :=
               Rules.issue ~rule:"user-rules" ~severity:Rules.Error ~path
                 (Printf.sprintf "could not read spec file: %s"
                    (Printexc.to_string exn))
               :: !all_diags);
  deduplicate ~reserved_ids !all_rules !all_diags

let to_rules (loaded : load_result) =
  List.map (fun sr -> sr.rule) loaded.rules

(** Wrap any malformed-rule diagnostics as a standard [Rules.rule] so they
    flow through the normal rule-pack pipeline with zero special cases. *)
let diagnostics_rule (loaded : load_result) : Rules.rule list =
  if loaded.diagnostics = [] then []
  else
    [
      {
        id = "user-rules";
        severity = Rules.Error;
        depth = Rules.P0;
        run = (fun _ctx -> loaded.diagnostics);
      };
    ]
