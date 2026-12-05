(** Rule layer: rules are queries over facts (docs/rules.borg).

    A rule declares an id, a severity, and the fact depth it needs.
    Rules never know about target-language internals beyond the fact
    vocabulary; adapters never know about rules. *)

type severity = Error | Warning

let string_of_severity = function Error -> "error" | Warning -> "warning"

type depth = P0 | P1

type issue = {
  rule : string;
  severity : severity;
  path : string;
  pos : Borge_lang.Ast.pos option;
  message : string;
}

(** Everything a rule may read. [facts] is the store contents; the
    file lists are context, not facts. *)
type context = {
  facts : Borge_facts.Facts.fact list;
  borg_files : string list;
  ocaml_files : string list;
  root : string;
}

type rule = {
  id : string;
  severity : severity;
  depth : depth;
  run : context -> issue list;
}

let issue ?pos ~rule ~severity ~path message =
  { rule; severity; path; pos; message }

let compare_issue (a : issue) (b : issue) =
  let c = compare a.path b.path in
  if c <> 0 then c
  else
    let al = match a.pos with Some p -> p.Borge_lang.Ast.line | None -> 0 in
    let bl = match b.pos with Some p -> p.Borge_lang.Ast.line | None -> 0 in
    let c = compare al bl in
    if c <> 0 then c
    else
      let ac = match a.pos with Some p -> p.Borge_lang.Ast.col | None -> 0 in
      let bc = match b.pos with Some p -> p.Borge_lang.Ast.col | None -> 0 in
      let c = compare ac bc in
      if c <> 0 then c
      else
        let c = compare a.rule b.rule in
        if c <> 0 then c else compare a.message b.message

(** The deepest fact depth the selected rules declare. Rule depth
    requirements are computed here, before adapters run, so p1 adapters
    execute only when a rule will consume typed facts (docs/adapters.borg,
    typedtree-layer). *)
let required_depth rules =
  if List.exists (fun r -> r.depth = P1) rules then P1 else P0

let run rules ctx =
  List.concat_map (fun r -> r.run ctx) rules |> List.sort compare_issue

(** Run only rules whose id matches, or every rule when [only] is None. *)
let select ?only rules =
  match only with
  | None -> rules
  | Some id -> List.filter (fun r -> r.id = id) rules

let format_issue (i : issue) =
  match i.pos with
  | Some p ->
      Printf.sprintf "%s:%d:%d: %s [%s] %s" i.path p.Borge_lang.Ast.line
        p.Borge_lang.Ast.col (string_of_severity i.severity) i.rule i.message
  | None ->
      Printf.sprintf "%s: %s [%s] %s" i.path
        (string_of_severity i.severity) i.rule i.message
