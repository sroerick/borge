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

let a pos s = Ast.Atom (pos, s)
let s_ pos v = Ast.String (pos, Ast.Quoted { q_content = v })
let l pos xs = Ast.List (pos, xs)

(** Resolve an inline path against the directory of its parent, keeping
    the result relative (no leading cwd). *)
let resolve parent child =
  Filename.concat (Filename.dirname parent) child
  |> String.split_on_char '/'
  |> List.filter (fun s -> s <> "" && s <> ".")
  |> String.concat "/"

let section_fact ~kind ~path node =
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
      [ make ~kind ~path ~pos ~payload:(name @ status @ doc) ]
  | _ -> []

let of_file ~path (file : Ast.file) =
  let facts = ref [] in
  let emit f = facts := f :: !facts in
  (* Sections live inside the project form, so scan the whole tree. *)
  Ast.fold_sexps file ()
    (fun () sexp ->
      match sexp with
      | Ast.List (_, Ast.Atom (_, ("section" | "subsection" as kind)) :: _) ->
          List.iter emit (section_fact ~kind ~path sexp);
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
