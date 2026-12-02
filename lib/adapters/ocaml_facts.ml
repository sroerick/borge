(** OCaml adapter: facts from compiler-libs parsetrees.

    Read-only. A parse failure in one file degrades that file to zero
    facts plus an advisory; it never aborts the run (docs/adapters.borg). *)

open Borge_facts

let pos_of_loc (loc : Location.t) : Borge_lang.Ast.pos =
  {
    line = loc.loc_start.pos_lnum;
    col = loc.loc_start.pos_cnum - loc.loc_start.pos_bol;
    offset = loc.loc_start.pos_cnum;
  }

let a = Facts.atom
let l = Facts.list
let s_ = Facts.string_

let module_name_of_path path =
  Filename.remove_extension (Filename.basename path) |> String.capitalize_ascii

(* --- Parsetree walk -------------------------------------------------- *)

let longident_name (lid : Longident.t) =
  String.concat "." (Longident.flatten lid)

let module_expr_name (m : Parsetree.module_expr) =
  match m.pmod_desc with
  | Pmod_ident { txt; _ } -> Some (longident_name txt)
  | _ -> None

let rec pat_name (p : Parsetree.pattern) =
  match p.ppat_desc with
  | Ppat_var { txt; _ } -> Some txt
  | Ppat_constraint (p, _) -> pat_name p
  | _ -> None

type ctx = { path : string; mutable out : Facts.fact list }

let emit ctx kind pos payload =
  ctx.out <- Facts.make ~kind ~path:ctx.path ~pos ~payload :: ctx.out

let rec_type = function
  | Asttypes.Recursive -> "true"
  | Asttypes.Nonrecursive -> "false"

let structure_facts ctx (str : Parsetree.structure) =
  List.iter
    (fun (item : Parsetree.structure_item) ->
      let pos = pos_of_loc item.pstr_loc in
      match item.pstr_desc with
      | Pstr_value (rec_flag, vbs) ->
          List.iter
            (fun (vb : Parsetree.value_binding) ->
              match pat_name vb.pvb_pat with
              | Some name ->
                  emit ctx "value-binding" (pos_of_loc vb.pvb_loc)
                    [ a (pos_of_loc vb.pvb_loc) name;
                      l (pos_of_loc vb.pvb_loc)
                        [ a (pos_of_loc vb.pvb_loc) "rec";
                          a (pos_of_loc vb.pvb_loc) (rec_type rec_flag) ] ]
              | None -> ())
            vbs
      | Pstr_type (_, tds) ->
          List.iter
            (fun (td : Parsetree.type_declaration) ->
              emit ctx "type-decl" (pos_of_loc td.ptype_loc)
                [ a (pos_of_loc td.ptype_loc) td.ptype_name.txt ])
            tds
      | Pstr_exception ext ->
          emit ctx "exception-decl" pos [ a pos ext.ptyexn_constructor.pext_name.txt ]
      | Pstr_module mb -> (
          match mb.pmb_name.txt with
          | Some name -> emit ctx "module-decl" pos [ a pos name ]
          | None -> ())
      | Pstr_recmodule mbs ->
          List.iter
            (fun (mb : Parsetree.module_binding) ->
              match mb.pmb_name.txt with
              | Some name ->
                  emit ctx "module-decl" (pos_of_loc mb.pmb_loc)
                    [ a (pos_of_loc mb.pmb_loc) name ]
              | None -> ())
            mbs
      | Pstr_open od -> (
          match module_expr_name od.popen_expr with
          | Some name -> emit ctx "open" pos [ a pos name ]
          | None -> ())
      | _ -> ())
    str

let signature_facts ctx (sig_ : Parsetree.signature) =
  List.iter
    (fun (item : Parsetree.signature_item) ->
      let pos = pos_of_loc item.psig_loc in
      match item.psig_desc with
      | Psig_value vd -> emit ctx "value-binding" pos [ a pos vd.pval_name.txt ]
      | Psig_type (_, tds) ->
          List.iter
            (fun (td : Parsetree.type_declaration) ->
              emit ctx "type-decl" (pos_of_loc td.ptype_loc)
                [ a (pos_of_loc td.ptype_loc) td.ptype_name.txt ])
            tds
      | Psig_exception ext ->
          emit ctx "exception-decl" pos [ a pos ext.ptyexn_constructor.pext_name.txt ]
      | Psig_module md -> (
          match md.pmd_name.txt with
          | Some name -> emit ctx "module-decl" pos [ a pos name ]
          | None -> ())
      | Psig_recmodule mds ->
          List.iter
            (fun (md : Parsetree.module_declaration) ->
              match md.pmd_name.txt with
              | Some name ->
                  emit ctx "module-decl" (pos_of_loc md.pmd_loc)
                    [ a (pos_of_loc md.pmd_loc) name ]
              | None -> ())
            mds
      | Psig_open od ->
          let name = longident_name od.popen_expr.txt in
          emit ctx "open" pos [ a pos name ]
      | _ -> ())
    sig_

(** Facts for one source string. [is_interface] selects .mli semantics. *)
let of_string ~path ~is_interface src =
  Lexer.init ();
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf path;
  let ctx = { path; out = [] } in
  let pos0 = { Borge_lang.Ast.line = 1; col = 0; offset = 0 } in
  emit ctx "module-binding" pos0
    [ a pos0 (module_name_of_path path);
      l pos0
        [ a pos0 "in-interface";
          a pos0 (if is_interface then "true" else "false") ] ];
  (if is_interface then signature_facts ctx (Parse.interface lexbuf)
   else structure_facts ctx (Parse.implementation lexbuf));
  List.iter
    (fun (text, loc) ->
      let pos = pos_of_loc loc in
      emit ctx "comment" pos [ s_ pos text ])
    (Lexer.comments ());
  List.sort
    (fun (x : Facts.fact) (y : Facts.fact) ->
      let c = compare x.pos.line y.pos.line in
      if c <> 0 then c
      else
        let c = compare x.pos.col y.pos.col in
        if c <> 0 then c else compare x.pos.offset y.pos.offset)
    (List.rev ctx.out)

let of_file path =
  let src = Util.read_file path in
  let is_interface = Filename.check_suffix path ".mli" in
  of_string ~path ~is_interface src

(** The adapter descriptor (docs/adapters.borg, contract): a predicate
    over the root spec's convention declaration plus the file extension,
    an extractor, and its declared depth (parse, p0). *)
let adapter : Adapter.t =
  {
    name = "ocaml";
    depth = Adapter.Parse;
    belongs =
      (fun ~convention ~path ->
        convention = "ocaml-dune"
        && (Filename.check_suffix path ".ml"
           || Filename.check_suffix path ".mli"));
    extract =
      (fun ~path src ->
        of_string ~path ~is_interface:(Filename.check_suffix path ".mli") src);
  }

(** All OCaml facts under [dir], files in sorted path order. A file that
    cannot be read or parsed degrades to zero facts plus an advisory. *)
let collect dir =
  Util.find_ocaml_files dir |> List.concat_map (Adapter.run_file adapter)
