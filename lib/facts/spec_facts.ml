(** Spec facts: what a .borg file declares, as data.

    Emitted by parsing spec files; rules never need to know the spec
    grammar themselves (docs/facts.borg, spec-facts). *)

open Borge_lang
open Facts

let sv_content = function
  | Ast.Quoted q -> q.q_content
  | Ast.Verbatim v -> v.v_content

let keyword_of = function
  | Ast.List (_, Ast.Atom (_, k) :: _) -> Some k
  | _ -> None

let name_of = function
  | Ast.List (_, _ :: Ast.Atom (_, n) :: _) -> Some n
  | Ast.List (_, _ :: Ast.String (_, sv) :: _) -> Some (sv_content sv)
  | _ -> None

let status_of = function
  | Ast.List (_, children) ->
      List.find_map
        (fun c ->
          match c with
          | Ast.List (_, Ast.Atom (_, "status") :: Ast.Atom (_, s) :: _) -> Some s
          | _ -> None)
        children
  | _ -> None

let atom_of = function
  | Ast.Atom (_, s) -> Some s
  | Ast.String (_, sv) -> Some (sv_content sv)
  | _ -> None

let exports_of = function
  | Ast.List (_, children) ->
      List.find_map
        (fun c ->
          match c with
          | Ast.List (_, h :: items) when atom_of h = Some "exports" ->
              Some (List.filter_map atom_of items)
          | _ -> None)
        children
  | _ -> None

let has_doc = function
  | Ast.List (_, children) ->
      List.exists
        (fun c ->
          match c with
          | Ast.List (_, Ast.Atom (_, "doc") :: _) -> true
          | _ -> false)
        children
  | _ -> false

let children = function Ast.List (_, xs) -> xs | _ -> []

let declarations keyword node =
  List.filter
    (fun form ->
      match form with
      | Ast.List (_, Ast.Atom (_, k) :: _) -> k = keyword
      | _ -> false)
    (children node)

let has_verify node =
  List.exists
    (fun form ->
      match form with
      | Ast.List (_, Ast.Atom (_, "verify") :: _ :: _) -> true
      | _ -> false)
    (children node)

let execution_metadata declaration =
  List.concat_map
    (fun form ->
      match form with
      | Ast.List (_, Ast.Atom (_, "scope") :: [ value ]) ->
          (match atom_of value with
          | Some scope when scope <> "" -> [ ("execution-scope", scope) ]
          | _ -> [])
      | Ast.List (_, Ast.Atom (_, "kind") :: [ value ]) ->
          (match atom_of value with
          | Some kind when kind <> "" -> [ ("execution-kind", kind) ]
          | _ -> [])
      | Ast.List (_, Ast.Atom (_, "depends") :: [ value ]) ->
          (match atom_of value with
          | Some dependency when dependency <> "" -> [ ("depends", dependency) ]
          | _ -> [])
      | _ -> [])
    (children declaration)

let a pos s = Ast.Atom (pos, s)
let s_ pos v = Ast.String (pos, Ast.Quoted { q_content = v })
let l pos xs = Ast.List (pos, xs)

(** Resolve an inline path against the directory of its parent, keeping
    the result relative (no leading cwd). *)
let resolve parent child =
  let combined = Filename.concat (Filename.dirname parent) child in
  let absolute = String.length combined > 0 && combined.[0] = '/' in
  let normalized =
    combined
    |> String.split_on_char '/'
    |> List.filter (fun s -> s <> "" && s <> ".")
    |> String.concat "/"
  in
  (if absolute then "/" else "") ^ normalized

let canonical_sexp sexp =
  let buf = Buffer.create 256 in
  Print.print_sexp 0 buf (ref []) sexp;
  Buffer.contents buf

let node_hashes node =
  match node with
  | Ast.List (pos, forms) ->
      let stripped =
        List.filter
          (fun form ->
            match keyword_of form with
            | Some ("status" | "execution" | "verify") -> false
            | _ -> true)
          forms
      in
      let node_hash =
        Util.Sha256.hex (canonical_sexp (Ast.List (pos, stripped)))
      in
      let verifies =
        List.filter
          (fun form ->
            match form with
            | Ast.List (_, Ast.Atom (_, "verify") :: _ :: _) -> true
            | _ -> false)
          (declarations "verify" node)
      in
      let verify_hash =
        if verifies = [] then ""
        else
          verifies |> List.map canonical_sexp |> String.concat "\n"
          |> Util.Sha256.hex
      in
      (node_hash, verify_hash)
  | _ -> ("", "")

let section_fact ~kind ~path ~node_path node =
  match node with
  | Ast.List (pos, _) ->
      let name =
        match name_of node with
        | Some n -> [ a pos n ]
        | None -> []
      in
      let status =
        match status_of node with
        | Some st -> [ l pos [ a pos "status"; a pos st ] ]
        | None -> []
      in
      let doc =
        [ l pos [ a pos "doc-exists"; a pos (if has_doc node then "true" else "false") ] ]
      in
      let segments = List.map (fun part -> l pos [ a pos "path-segment"; s_ pos part ]) node_path in
      let executions = declarations "execution" node in
      let declaration =
        if executions = [] then
          [ l pos [ a pos "execution-declared"; a pos "false" ] ]
        else
          List.map
            (fun _ -> l pos [ a pos "execution-declared"; a pos "true" ])
            executions
      in
      let execution =
        List.concat_map
          (fun declaration ->
            List.map
              (fun (key, value) -> l pos [ a pos key; s_ pos value ])
              (execution_metadata declaration))
          executions
      in
      let verification =
        [ l pos
            [ a pos "verification-declared";
              a pos (if has_verify node then "true" else "false") ] ]
      in
      let node_hash, verify_hash = node_hashes node in
      let hashes =
        [
          l pos [ a pos "node-sha256"; s_ pos node_hash ];
          l pos [ a pos "verify-sha256"; s_ pos verify_hash ];
        ]
      in
      [ make ~kind ~path ~pos
          ~payload:
            (name @ status @ doc @ segments @ declaration @ execution
           @ verification @ hashes) ]
  | _ -> []

let of_file ~path (file : Ast.file) =
  let facts = ref [] in
  let emit f = facts := f :: !facts in
  (* Sections live inside the project form. One ancestry-aware walk emits
     their facts; the second, generic walk handles the remaining vocabulary. *)
  let rec walk_sections ancestors sexp =
    match sexp with
    | Ast.List (_, Ast.Atom (_, ("section" | "subsection" as kind)) :: _) ->
        let node_path =
          match name_of sexp with Some name -> ancestors @ [ name ] | None -> ancestors
        in
        List.iter emit (section_fact ~kind ~path ~node_path sexp);
        List.iter (walk_sections node_path) (children sexp)
    | Ast.List (_, xs) -> List.iter (walk_sections ancestors) xs
    | _ -> ()
  in
  List.iter
    (fun (swc : Ast.sexp_with_comments) -> walk_sections [] swc.node)
    file.top_level;
  Ast.fold_sexps file ()
    (fun () sexp ->
      match sexp with
      | Ast.List (_, Ast.Atom (_, ("section" | "subsection")) :: _) ->
          (match (name_of sexp, exports_of sexp) with
          | Some name, Some exports ->
              let pos = Ast.start_pos_of sexp in
              emit
                (make ~kind:"exports" ~path ~pos
                   ~payload:
                     [ a pos name; l pos (List.map (a pos) exports) ])
          | _ -> ())
      | Ast.List (_, Ast.Atom (_, "project") :: _) -> (
          match (name_of sexp, exports_of sexp) with
          | Some name, Some exports ->
              let pos = Ast.start_pos_of sexp in
              emit
                (make ~kind:"exports" ~path ~pos
                   ~payload:
                     [ a pos name; l pos (List.map (a pos) exports) ])
          | _ -> ())
      | Ast.List (pos, Ast.Atom (_, "status") :: Ast.Atom (_, v) :: _) ->
          emit (make ~kind:"status-value" ~path ~pos ~payload:[ a pos v ])
      | Ast.List (pos, Ast.Atom (_, "convention") :: Ast.Atom (_, v) :: _) ->
          emit (make ~kind:"convention" ~path ~pos ~payload:[ a pos v ])
      | Ast.List (pos, Ast.Atom (_, "inline") :: Ast.String (_, sv) :: _) ->
          let child = resolve path (sv_content sv) in
          emit
            (make ~kind:"inline-edge" ~path ~pos
               ~payload:[ s_ pos path; s_ pos child ])
      | _ -> ());
  Ast.iter_comments file (fun attachment ->
      match attachment with
      | Ast.Plain _ -> ()
      | Ast.Annotated c ->
          let authors =
            match c.Ast.authorship with
            | Ast.Single s -> [ s ]
            | Ast.Multiple l -> l
          in
          let ty =
            match c.Ast.comment_type with
            | Ast.Untyped -> "note"
            | Ast.Typed t -> t
          in
          let pos = { Ast.line = c.Ast.start_line; col = 0; offset = 0 } in
          List.iter
            (fun author ->
              emit
                (make ~kind:"comment" ~path ~pos
                   ~payload:
                     [ l pos [ a pos "author"; a pos author ];
                       l pos [ a pos "type"; a pos ty ] ]))
            authors);
  (* Deterministic: source order within the file. Comment facts carry
     line-only positions, so compare on (line, col, offset). *)
  List.sort
    (fun (x : fact) (y : fact) ->
      let c = compare x.pos.line y.pos.line in
      if c <> 0 then c
      else
        let c = compare x.pos.col y.pos.col in
        if c <> 0 then c else compare x.pos.offset y.pos.offset)
    (List.rev !facts)
