(** Pure status derivation and `--check` verification for executable Borge leaves
    (docs/org-tree-node-contract.md §4.6.3–4.6.4). *)

open Borge_lang

type node_evidence = {
  ev_node_sha256 : string;
  ev_verify_sha256 : string;
  landed : bool;
  verified : bool;
  lease_live : bool;
  refuse : string option;
}

type diagnostic = {
  file : string;
  section : string;
  kind : [ `Refused | `Stale ];
  detail : string;
}

type check_result = {
  checked_leaves : int;
  updated_files : string list;
  diagnostics : diagnostic list;
}

let keyword_of = function
  | Ast.List (_, Ast.Atom (_, k) :: _) -> Some k
  | _ -> None

let name_of = function
  | Ast.List (_, Ast.Atom _ :: Ast.Atom (_, n) :: _) -> Some n
  | Ast.List (_, Ast.Atom _ :: Ast.String (_, Ast.Quoted q) :: _) -> Some q.q_content
  | _ -> None

let children = function Ast.List (_, xs) -> xs | _ -> []

let status_forms node =
  List.filter (fun f -> keyword_of f = Some "status") (children node)

let status_value_of form =
  match form with
  | Ast.List (_, [ Ast.Atom (_, "status"); Ast.Atom (_, v) ]) -> Some v
  | _ -> None

let has_execution node =
  List.exists (fun f -> keyword_of f = Some "execution") (children node)

let has_subsection node =
  List.exists
    (fun f ->
      match keyword_of f with Some ("section" | "subsection") -> true | _ -> false)
    (children node)

let load_evidence path =
  let tbl = Hashtbl.create 32 in
  match path with
  | None -> Ok tbl
  | Some p -> (
      try
        let json = Yojson.Safe.from_file p in
        let open Yojson.Safe.Util in
        let nodes =
          match json |> member "nodes" with
          | `Assoc entries -> entries
          | `Null -> (match json with `Assoc entries -> entries | _ -> [])
          | _ -> []
        in
        List.iter
          (fun (k, v) ->
            let str field =
              match v |> member field with `String s -> s | _ -> ""
            in
            let flag field =
              match v |> member field with `Bool b -> b | _ -> false
            in
            let refuse =
              match v |> member "refuse" with
              | `String s when s <> "" -> Some s
              | _ -> None
            in
            Hashtbl.replace tbl k
              {
                ev_node_sha256 = str "node_sha256";
                ev_verify_sha256 = str "verify_sha256";
                landed = flag "landed";
                verified = flag "verified";
                lease_live = flag "lease_live";
                refuse;
              })
          nodes;
        Ok tbl
      with e -> Error (Printexc.to_string e))

let derive_status ~has_evidence ~node_sha ~verify_sha ~stored ev =
  match stored with
  | Some "deprecated" -> Ok "deprecated"
  | _ -> (
      match ev with
      | None when has_evidence -> Ok "planned"
      | None -> (
          match stored with
          | Some "partial" -> Error "partial is never allowed on an executable leaf"
          | Some s -> Ok s
          | None -> Error "executable leaf is missing an explicit status form")
      | Some e -> (
          match e.refuse with
          | Some reason -> Error reason
          | None ->
              let node_match = e.ev_node_sha256 <> "" && e.ev_node_sha256 = node_sha in
              let verify_match =
                verify_sha <> "" && e.ev_verify_sha256 = verify_sha
              in
              if node_match && e.landed && e.verified && verify_match then
                Ok "verified"
              else if node_match && e.landed then Ok "implemented"
              else if node_match && e.lease_live then Ok "in-progress"
              else Ok "planned"))

let make_status_form pos new_status =
  Ast.List (pos, [ Ast.Atom (pos, "status"); Ast.Atom (pos, new_status) ])

let replace_or_insert_status pos forms new_status =
  let replaced = ref false in
  let out =
    List.map
      (fun f ->
        if keyword_of f = Some "status" then (
          replaced := true;
          let fpos =
            match f with
            | Ast.List (p, _) | Ast.Atom (p, _) | Ast.String (p, _) -> p
          in
          make_status_form fpos new_status)
        else f)
      forms
  in
  if !replaced then out
  else
    match out with
    | head :: name :: rest ->
        let ins_pos =
          match name with
          | Ast.List (p, _) | Ast.Atom (p, _) | Ast.String (p, _) -> p
        in
        head :: name :: make_status_form ins_pos new_status :: rest
    | other -> other @ [ make_status_form pos new_status ]

let process_file ~path ~evidence ~has_evidence ~apply =
  let text = Util.read_file path in
  let file_ast = Parse.parse_file text in
  let diags = ref [] in
  let leaves = ref 0 in
  let modified = ref false in
  let rec rewrite_form rev_path form =
    match form with
    | Ast.List (pos, forms) -> (
        match keyword_of form with
        | Some ("section" | "subsection") ->
            let seg = Option.value ~default:"?" (name_of form) in
            let next_rev = seg :: rev_path in
            let section_path = String.concat "/" (List.rev next_rev) in
            if has_execution form && not (has_subsection form) then (
              incr leaves;
              let statuses = status_forms form in
              if List.length statuses > 1 then (
                diags :=
                  {
                    file = path;
                    section = section_path;
                    kind = `Refused;
                    detail = "duplicate status form on executable leaf";
                  }
                  :: !diags;
                form)
              else
                let stored =
                  match statuses with [ sf ] -> status_value_of sf | _ -> None
                in
                let node_sha, verify_sha = Spec_facts.node_hashes form in
                let key_full = path ^ "#" ^ section_path in
                let ev =
                  match Hashtbl.find_opt evidence key_full with
                  | Some _ as hit -> hit
                  | None -> Hashtbl.find_opt evidence section_path
                in
                match derive_status ~has_evidence ~node_sha ~verify_sha ~stored ev with
                | Error msg ->
                    diags :=
                      {
                        file = path;
                        section = section_path;
                        kind = `Refused;
                        detail = msg;
                      }
                      :: !diags;
                    form
                | Ok target ->
                    if stored = Some target then form
                    else if apply then (
                      modified := true;
                      Ast.List (pos, replace_or_insert_status pos forms target))
                    else (
                      diags :=
                        {
                          file = path;
                          section = section_path;
                          kind = `Stale;
                          detail =
                            Printf.sprintf "stored=%s derived=%s"
                              (Option.value ~default:"(none)" stored)
                              target;
                        }
                        :: !diags;
                      form))
            else
              Ast.List (pos, List.map (rewrite_form next_rev) forms)
        | _ -> Ast.List (pos, List.map (rewrite_form rev_path) forms))
    | atom -> atom
  in
  let new_top =
    List.map
      (fun (swc : Ast.sexp_with_comments) ->
        { swc with node = rewrite_form [] swc.node })
      file_ast.top_level
  in
  if apply && !modified then (
    let rendered = Print.print_file { file_ast with top_level = new_top } in
    Util.write_file path rendered);
  (!leaves, !modified, List.rev !diags)

let run ~paths ~evidence_path ~check =
  match load_evidence evidence_path with
  | Error msg -> Error ("evidence load failed: " ^ msg)
  | Ok evidence ->
      let total_leaves = ref 0 in
      let updated = ref [] in
      let all_diags = ref [] in
      let has_evidence = evidence_path <> None in
      List.iter
        (fun path ->
          match process_file ~path ~evidence ~has_evidence ~apply:(not check) with
          | leaves, changed, diags ->
              total_leaves := !total_leaves + leaves;
              if changed then updated := path :: !updated;
              all_diags := List.rev_append diags !all_diags
          | exception Error.Parse_error e ->
              all_diags :=
                {
                  file = path;
                  section = "";
                  kind = `Refused;
                  detail =
                    Printf.sprintf "parse error at %d:%d: %s" e.line e.column
                      e.message;
                }
                :: !all_diags)
        paths;
      Ok
        {
          checked_leaves = !total_leaves;
          updated_files = List.rev !updated;
          diagnostics = List.rev !all_diags;
        }
