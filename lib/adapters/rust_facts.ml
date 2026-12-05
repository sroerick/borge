(** Rust adapter: facts from rustdoc JSON outputs
    (docs/adapters.borg, other-languages).

    Read-only. Never hand-parses Rust source; instead consumes rustdoc JSON
    ([rustdoc --output-format json] artifacts or a rustdoc sidecar binary).
    Failures degrade to zero facts plus an advisory via [Adapter]. *)

open Borge_facts

let a = Facts.atom
let s_ = Facts.string_
let l = Facts.list
let pos0 = { Borge_lang.Ast.line = 1; col = 0; offset = 0 }

let id_to_string = function
  | `String s -> Some s
  | `Int n -> Some (string_of_int n)
  | _ -> None

let visibility_of fields =
  match List.assoc_opt "visibility" fields with
  | Some (`String "public") -> "public"
  | Some (`String "crate") -> "crate"
  | Some (`String "default") -> "private"
  | Some (`String s) when s <> "" -> s
  | Some (`Assoc (("restricted", _) :: _)) -> "restricted"
  | _ -> "private"

let has_docs fields =
  match List.assoc_opt "docs" fields with
  | Some (`String s) -> String.trim s <> ""
  | _ -> false

let span_of ~fallback fields =
  match List.assoc_opt "span" fields with
  | Some (`Assoc sf) ->
      let path =
        match List.assoc_opt "filename" sf with
        | Some (`String p) when p <> "" -> p
        | _ -> fallback
      in
      let line, col =
        match List.assoc_opt "begin" sf with
        | Some (`List [ `Int ln; `Int c ]) -> (max 1 ln, max 0 c)
        | _ -> (1, 0)
      in
      (path, { Borge_lang.Ast.line; col; offset = 0 })
  | _ -> (fallback, pos0)

let fact_kind_of_inner = function
  | `Assoc ((tag, _) :: _) -> (
      match tag with
      | "module" -> Some "rust-module"
      | "function" -> Some "rust-fn"
      | "struct" -> Some "rust-struct"
      | "enum" -> Some "rust-enum"
      | "trait" -> Some "rust-trait"
      | "type_alias" -> Some "rust-type"
      | "constant" | "static" -> Some "rust-const"
      | "macro" | "proc_macro" -> Some "rust-macro"
      | "union" -> Some "rust-union"
      | _ -> None)
  | _ -> None

let is_local_crate fields =
  match List.assoc_opt "crate_id" fields with
  | Some (`Int n) -> n = 0
  | _ -> true

(** Parse a rustdoc JSON payload into deterministic Borge facts. *)
let of_json_string ~path src =
  let trimmed = String.trim src in
  if trimmed = "" then failwith "empty rustdoc JSON";
  match Yojson.Safe.from_string trimmed with
  | `Assoc top -> (
      let root_id =
        match List.assoc_opt "root" top |> Option.map id_to_string with
        | Some (Some id) -> id
        | _ -> failwith "invalid rustdoc JSON: missing root id"
      in
      let index_entries =
        match List.assoc_opt "index" top with
        | Some (`Assoc entries) -> entries
        | _ -> failwith "invalid rustdoc JSON: missing index object"
      in
      let format_version =
        match List.assoc_opt "format_version" top with
        | Some (`Int n) -> Some n
        | _ -> None
      in
      let crate_version =
        match List.assoc_opt "crate_version" top with
        | Some (`String v) when v <> "" -> Some v
        | _ -> None
      in
      let facts = ref [] in
      let emit f = facts := f :: !facts in
      List.iter
        (fun (id, item_json) ->
          match item_json with
          | `Assoc fields when is_local_crate fields ->
              let item_path, pos = span_of ~fallback:path fields in
              let name_opt =
                match List.assoc_opt "name" fields with
                | Some (`String n) when n <> "" -> Some n
                | _ -> None
              in
              if id = root_id then begin
                let crate_name = Option.value ~default:id name_opt in
                let fv_payload =
                  match format_version with
                  | Some n -> [ l pos [ a pos "format-version"; a pos (string_of_int n) ] ]
                  | None -> []
                in
                let cv_payload =
                  match crate_version with
                  | Some v -> [ l pos [ a pos "crate-version"; s_ pos v ] ]
                  | None -> []
                in
                emit
                  (Facts.make ~kind:"rust-crate" ~path:item_path ~pos
                     ~payload:
                       (Adapter.atom_or_string pos crate_name
                        :: (fv_payload @ cv_payload)))
              end;
              (match (name_opt, List.assoc_opt "inner" fields) with
              | Some name, Some inner -> (
                  match fact_kind_of_inner inner with
                  | Some kind ->
                      let vis = visibility_of fields in
                      let documented = if has_docs fields then "true" else "false" in
                      emit
                        (Facts.make ~kind ~path:item_path ~pos
                           ~payload:
                             [
                               Adapter.atom_or_string pos name;
                               l pos [ a pos "visibility"; Adapter.atom_or_string pos vis ];
                               l pos [ a pos "doc-exists"; a pos documented ];
                             ])
                  | None -> ())
              | _ -> ())
          | _ -> ())
        index_entries;
      Adapter.sort_facts !facts)
  | _ -> failwith "invalid rustdoc JSON: top-level value must be an object"

(** The adapter descriptor (docs/adapters.borg, contract + other-languages):
    claims [rust-cargo] files and extracts facts from rustdoc JSON. *)
let adapter : Adapter.t =
  {
    name = "rust";
    depth = Adapter.Parse;
    belongs =
      (fun ~convention ~path ->
        convention = "rust-cargo"
        && (Filename.check_suffix path ".rs"
           || Filename.basename path = "Cargo.toml"
           || Filename.check_suffix path ".rustdoc.json"));
    extract = (fun ~path src -> of_json_string ~path src);
  }

let find_rustdoc_json_files dir =
  let skip_with_target = "target" :: Util.skip_dirs in
  let explicit =
    Util.walk_files_with_skip ~skip:skip_with_target dir
    |> List.filter (fun p -> Filename.check_suffix p ".rustdoc.json")
  in
  let target_doc = Filename.concat (Filename.concat dir "target") "doc" in
  let target_jsons =
    if Sys.file_exists target_doc && Sys.is_directory target_doc then
      match Sys.readdir target_doc with
      | exception Sys_error _ -> []
      | entries ->
          Array.to_list entries
          |> List.filter (fun e -> Filename.check_suffix e ".json")
          |> List.map (Filename.concat target_doc)
          |> List.filter (fun p ->
                 try not (Sys.is_directory p) with Sys_error _ -> false)
    else []
  in
  List.sort_uniq String.compare (explicit @ target_jsons)

let normalize_paths dir facts =
  List.map
    (fun (f : Facts.fact) ->
      { f with Facts.path = Util.relative_to dir f.Facts.path })
    facts

(** Invoke an external rustdoc JSON sidecar binary read-only on [dir] and
    parse its JSON stdout. Failures degrade to zero facts plus an advisory. *)
let of_sidecar ~sidecar dir =
  Adapter.run_sidecar adapter ~cmd:sidecar ~args:[ dir ] ~path:dir
  |> normalize_paths dir
  |> Adapter.sort_facts

(** Collect Rust facts under [dir]: runs the configured sidecar (if any, via
    [?sidecar] or [BORGE_RUST_SIDECAR]) plus any [*.rustdoc.json] or
    [target/doc/*.json] artifacts in sorted path order. *)
let collect ?sidecar ?(depth = Adapter.Parse) dir =
  if not (Adapter.enabled ~needed:depth adapter) then []
  else
    let sidecar_cmd =
      match sidecar with
      | Some s when s <> "" -> Some s
      | _ -> (
          match Sys.getenv_opt "BORGE_RUST_SIDECAR" with
          | Some s when String.trim s <> "" -> Some (String.trim s)
          | _ -> None)
    in
    let sidecar_facts =
      match sidecar_cmd with
      | Some cmd -> of_sidecar ~sidecar:cmd dir
      | None -> []
    in
    let file_facts =
      find_rustdoc_json_files dir
      |> List.concat_map (Adapter.run_file adapter)
      |> normalize_paths dir
    in
    Adapter.sort_facts (sidecar_facts @ file_facts)
