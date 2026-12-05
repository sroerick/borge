(** Go adapter: facts from go/packages and go/types toolchain or sidecar
    JSON outputs (docs/adapters.borg, other-languages).

    Read-only. Never hand-parses Go source; instead consumes JSON emitted
    by [go list -json] or a [go/packages]/[go/types] sidecar binary.
    Failures degrade to zero facts plus an advisory via [Adapter]. *)

open Borge_facts

let a = Facts.atom
let s_ = Facts.string_
let l = Facts.list
let pos0 = { Borge_lang.Ast.line = 1; col = 0; offset = 0 }

let assoc_opt keys fields =
  List.find_map (fun k -> List.assoc_opt k fields) keys

let string_field keys fields =
  match assoc_opt keys fields with
  | Some (`String s) when s <> "" -> Some s
  | _ -> None

let int_field ~default keys fields =
  match assoc_opt keys fields with
  | Some (`Int n) -> n
  | _ -> default

let bool_field keys fields =
  match assoc_opt keys fields with
  | Some (`Bool b) -> Some b
  | _ -> None

let string_list_field keys fields =
  match assoc_opt keys fields with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | Some (`Assoc kvs) ->
      (* go/packages encodes Imports as a map keyed by import path. *)
      List.map fst kvs |> List.sort String.compare
  | _ -> []

let is_go_exported name =
  String.length name > 0 && name.[0] >= 'A' && name.[0] <= 'Z'

let resolve_decl_path ~pkg_dir ~fallback file =
  match file with
  | Some f when f <> "" ->
      if Filename.is_relative f && pkg_dir <> "" then
        Filename.concat pkg_dir f
      else f
  | _ -> if pkg_dir <> "" then pkg_dir else fallback

let decl_fact ~pkg_dir ~fallback = function
  | `Assoc fields -> (
      match string_field [ "name"; "Name" ] fields with
      | None -> None
      | Some name ->
          let raw_kind =
            match string_field [ "kind"; "Kind" ] fields with
            | Some k -> String.lowercase_ascii k
            | None -> "func"
          in
          let line = max 1 (int_field ~default:1 [ "line"; "Line" ] fields) in
          let col = max 0 (int_field ~default:0 [ "col"; "Col"; "column" ] fields) in
          let pos = { Borge_lang.Ast.line; col; offset = 0 } in
          let path =
            resolve_decl_path ~pkg_dir ~fallback
              (string_field [ "file"; "File"; "filename" ] fields)
          in
          let exported =
            match bool_field [ "exported"; "Exported" ] fields with
            | Some b -> b
            | None -> is_go_exported name
          in
          let sig_payload =
            match string_field [ "signature"; "Signature"; "type"; "Type" ] fields with
            | Some ty ->
                [ l pos [ a pos "signature"; s_ pos (Adapter.flatten_line ty) ] ]
            | None -> []
          in
          let exp_node =
            l pos [ a pos "exported"; a pos (if exported then "true" else "false") ]
          in
          let name_node = Adapter.atom_or_string pos name in
          let kind, extra =
            match raw_kind with
            | "func" -> ("go-func", [])
            | "method" -> ("go-func", [ l pos [ a pos "kind"; a pos "method" ] ])
            | "type" | "struct" | "interface" ->
                ("go-type", [ l pos [ a pos "kind"; a pos raw_kind ] ])
            | "var" | "const" ->
                ("go-value", [ l pos [ a pos "kind"; a pos raw_kind ] ])
            | other ->
                ("go-decl", [ l pos [ a pos "kind"; Adapter.atom_or_string pos other ] ])
          in
          Some
            (Facts.make ~kind ~path ~pos
               ~payload:(name_node :: extra @ [ exp_node ] @ sig_payload)))
  | _ -> None

let has_package_shape fields =
  List.exists
    (fun k -> List.mem_assoc k fields)
    [ "ImportPath"; "PkgPath"; "ID"; "Name"; "GoFiles";
      "import_path"; "pkg_path"; "name"; "go_files"; "decls"; "Decls" ]

let facts_of_package ~fallback = function
  | `Assoc fields when has_package_shape fields ->
      let pkg_dir = Option.value ~default:"" (string_field [ "Dir"; "dir" ] fields) in
      let pkg_path = if pkg_dir <> "" then pkg_dir else fallback in
      let pkg_name =
        match string_field [ "Name"; "name" ] fields with
        | Some n -> n
        | None -> Filename.basename pkg_path
      in
      let import_path =
        match string_field [ "ImportPath"; "PkgPath"; "ID"; "import_path"; "pkg_path" ] fields with
        | Some ip -> ip
        | None -> pkg_name
      in
      let files =
        string_list_field [ "GoFiles"; "go_files" ] fields
        |> List.sort_uniq String.compare
      in
      let pkg_fact =
        Facts.make ~kind:"go-package" ~path:pkg_path ~pos:pos0
          ~payload:
            [
              Adapter.atom_or_string pos0 pkg_name;
              l pos0 [ a pos0 "import-path"; s_ pos0 import_path ];
              l pos0 [ a pos0 "files"; l pos0 (List.map (s_ pos0) files) ];
            ]
      in
      let imports =
        string_list_field [ "Imports"; "imports" ] fields
        |> List.sort_uniq String.compare
        |> List.map (fun imp ->
               Facts.make ~kind:"go-import" ~path:pkg_path ~pos:pos0
                 ~payload:[ s_ pos0 imp ])
      in
      let decls =
        match assoc_opt [ "Decls"; "decls"; "Symbols"; "symbols" ] fields with
        | Some (`List xs) ->
            List.filter_map (decl_fact ~pkg_dir ~fallback) xs
        | _ -> []
      in
      pkg_fact :: (imports @ decls)
  | _ -> failwith "unrecognized Go toolchain JSON package object"

let extract_packages json =
  match json with
  | `List xs -> xs
  | `Assoc fields -> (
      match assoc_opt [ "packages"; "Packages" ] fields with
      | Some (`List xs) -> xs
      | Some _ -> failwith "invalid Go toolchain JSON: packages must be a list"
      | None -> [ json ])
  | _ -> failwith "invalid Go toolchain JSON: expected object or array"

(** Parse Go toolchain / sidecar JSON (single object, array, wrapper
    [{ "packages": [...] }], or concatenated objects from [go list -json]). *)
let of_json_string ~path src =
  let trimmed = String.trim src in
  if trimmed = "" then failwith "empty Go toolchain JSON";
  let values =
    Yojson.Safe.seq_from_string trimmed |> List.of_seq
  in
  if values = [] then failwith "empty Go toolchain JSON";
  values
  |> List.concat_map extract_packages
  |> List.concat_map (facts_of_package ~fallback:path)
  |> Adapter.sort_facts

(** The adapter descriptor (docs/adapters.borg, contract + other-languages):
    claims [go-modules] files and extracts facts from Go toolchain JSON. *)
let adapter : Adapter.t =
  {
    name = "go";
    depth = Adapter.Parse;
    belongs =
      (fun ~convention ~path ->
        convention = "go-modules"
        && (Filename.check_suffix path ".go"
           || Filename.basename path = "go.mod"
           || Filename.check_suffix path ".go-facts.json"
           || Filename.basename path = "go-packages.json"));
    extract = (fun ~path src -> of_json_string ~path src);
  }

let find_go_json_files dir =
  Util.walk_files dir
  |> List.filter (fun p ->
         Filename.check_suffix p ".go-facts.json"
         || Filename.basename p = "go-packages.json")

let normalize_paths dir facts =
  List.map
    (fun (f : Facts.fact) ->
      { f with Facts.path = Util.relative_to dir f.Facts.path })
    facts

(** Invoke an external go/packages or go/types sidecar binary read-only on
    [dir] and parse its JSON stdout. Failures degrade to zero facts plus an
    advisory. *)
let of_sidecar ~sidecar dir =
  Adapter.run_sidecar adapter ~cmd:sidecar ~args:[ dir ] ~path:dir
  |> normalize_paths dir
  |> Adapter.sort_facts

(** Collect Go facts under [dir]: runs the configured sidecar (if any, via
    [?sidecar] or [BORGE_GO_SIDECAR]) plus any pre-generated [*.go-facts.json]
    / [go-packages.json] toolchain artifacts in sorted path order. *)
let collect ?sidecar ?(depth = Adapter.Parse) dir =
  if not (Adapter.enabled ~needed:depth adapter) then []
  else
    let sidecar_cmd =
      match sidecar with
      | Some s when s <> "" -> Some s
      | _ -> (
          match Sys.getenv_opt "BORGE_GO_SIDECAR" with
          | Some s when String.trim s <> "" -> Some (String.trim s)
          | _ -> None)
    in
    let sidecar_facts =
      match sidecar_cmd with
      | Some cmd -> of_sidecar ~sidecar:cmd dir
      | None -> []
    in
    let file_facts =
      find_go_json_files dir
      |> List.concat_map (Adapter.run_file adapter)
      |> normalize_paths dir
    in
    Adapter.sort_facts (sidecar_facts @ file_facts)
