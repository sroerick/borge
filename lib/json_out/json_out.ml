(** Deterministic JSON views for the analysis commands.

    Every serializer takes plain data and emits one compact JSON value
    with a fixed key order, so output is byte-stable across runs and
    safe to diff or snapshot in tests. *)

module R = Borge_rules.Rules

let to_string (j : Yojson.Safe.t) = Yojson.Safe.to_string j

let pos_line = function
  | Some (p : Borge_lang.Ast.pos) -> `Int p.Borge_lang.Ast.line
  | None -> `Null

let pos_col = function
  | Some (p : Borge_lang.Ast.pos) -> `Int p.Borge_lang.Ast.col
  | None -> `Null

let issue (i : R.issue) =
  `Assoc
    [ ("rule", `String i.rule);
      ("severity", `String (R.string_of_severity i.severity));
      ("path", `String i.path);
      ("line", pos_line i.pos);
      ("col", pos_col i.pos);
      ("message", `String i.message) ]

let issues (is : R.issue list) =
  let errors =
    List.length (List.filter (fun (i : R.issue) -> i.severity = R.Error) is)
  in
  `Assoc
    [ ("issues", `List (List.map issue is));
      ("errors", `Int errors);
      ("warnings", `Int (List.length is - errors)) ]

let balance_ok ~max_depth =
  `Assoc [ ("balanced", `Bool true); ("max_depth", `Int max_depth) ]

let balance_errors messages =
  `Assoc
    [ ("balanced", `Bool false);
      ("errors", `List (List.map (fun m -> `String m) messages)) ]

let parse_ok ~project ~sections ~statuses =
  `Assoc
    [ ("valid", `Bool true);
      ("project", (match project with Some p -> `String p | None -> `Null));
      ("sections", `Int sections);
      ("statuses", `Assoc (List.map (fun (k, v) -> (k, `Int v)) statuses)) ]

let parse_error ~path ~line ~col ~message =
  `Assoc
    [ ("valid", `Bool false);
      ("path", `String path);
      ("line", `Int line);
      ("col", `Int col);
      ("message", `String message) ]

type row = {
  path : string;
  implemented : int;
  verified : int;
  in_progress : int;
  planned : int;
  deprecated : int;
}

let row (r : row) =
  `Assoc
    [ ("path", `String r.path);
      ("implemented", `Int r.implemented);
      ("verified", `Int r.verified);
      ("in_progress", `Int r.in_progress);
      ("planned", `Int r.planned);
      ("deprecated", `Int r.deprecated) ]

let report ~rows ~totals ~total ~completion =
  `Assoc
    [ ("files", `List (List.map row rows));
      ("totals", row totals);
      ("total", `Int total);
      ("completion", `Float completion) ]

let stats ~facts ~kinds ~sections ~statuses =
  `Assoc
    [ ("facts", `Int facts);
      ("kinds", `Assoc (List.map (fun (k, v) -> (k, `Int v)) kinds));
      ("sections", `Int sections);
      ("statuses", `Assoc (List.map (fun (k, v) -> (k, `Int v)) statuses)) ]
