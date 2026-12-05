(** Typedtree adapter: the optional p1 depth (docs/adapters.borg,
    typedtree-layer).

    Reads [.cmt]/[.cmti] via compiler-libs [Cmt_format] for inferred types
    and real signatures. Optional: [collect] is a no-op unless the rule
    layer's computed requirement asks for p1, so a p0 run pays no typed
    cost at all. Read-only; a bad archive degrades to zero facts plus an
    advisory through the adapter contract. *)

open Borge_facts

let a = Facts.atom
let s_ = Facts.string_

let pos_of_loc = Ocaml_facts.pos_of_loc

let pos0 = { Borge_lang.Ast.line = 1; col = 0; offset = 0 }

(** One fact is one line (docs/facts.borg, fact-shape), so printed types
    are flattened to single-line text. *)
let flatten s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\n' | '\r' | '\t' -> Buffer.add_char b ' '
      | c -> Buffer.add_char b c)
    s;
  let s = Buffer.contents b in
  let b = Buffer.create (String.length s) in
  String.iteri
    (fun i c ->
      if c <> ' ' || i = 0 || s.[i - 1] <> ' ' then Buffer.add_char b c)
    s;
  String.trim (Buffer.contents b)

(** Source file a typed unit came from: the archive records it, and the
    fact vocabulary reports source paths, never build artifacts. *)
let source_path ~fallback (infos : Cmt_format.cmt_infos) =
  match infos.cmt_sourcefile with Some p when p <> "" -> p | _ -> fallback

let type_string env ty =
  match
    Printtyp.wrap_printing_env ~error:false env (fun () ->
        Format.asprintf "%a" Printtyp.type_scheme ty)
  with
  | s -> flatten s
  | exception _ -> "<unprintable>"

type ctx = { path : string; env : Env.t; mutable out : Facts.fact list }

let emit ctx kind pos payload =
  ctx.out <- Facts.make ~kind ~path:ctx.path ~pos ~payload :: ctx.out

let emit_value ctx (pat : Typedtree.pattern) =
  match pat.pat_desc with
  | Typedtree.Tpat_var (_, { txt; _ }, _) ->
      let pos = pos_of_loc pat.pat_loc in
      emit ctx "typed-value" pos
        [ a pos txt; s_ pos (type_string ctx.env pat.pat_type) ]
  | _ -> ()

let emit_type_decl ctx (td : Typedtree.type_declaration) =
  let pos = pos_of_loc td.typ_loc in
  let manifest_node =
    match td.typ_manifest with
    | Some ct -> s_ pos (type_string ctx.env ct.ctyp_type)
    | None -> a pos "abstract"
  in
  emit ctx "typed-type" pos [ a pos td.typ_name.txt; manifest_node ]

let structure_facts ctx (str : Typedtree.structure) =
  List.iter
    (fun (item : Typedtree.structure_item) ->
      let item_ctx = { ctx with env = item.str_env } in
      (match item.str_desc with
      | Typedtree.Tstr_value (_, vbs) ->
          List.iter
            (fun (vb : Typedtree.value_binding) -> emit_value item_ctx vb.vb_pat)
            vbs
      | Typedtree.Tstr_type (_, tds) -> List.iter (emit_type_decl item_ctx) tds
      | _ -> ());
      ctx.out <- item_ctx.out)
    str.str_items

let signature_facts ctx (signature : Typedtree.signature) =
  List.iter
    (fun (item : Typedtree.signature_item) ->
      let item_ctx = { ctx with env = item.sig_env } in
      (match item.sig_desc with
      | Typedtree.Tsig_value vd ->
          let pos = pos_of_loc vd.val_loc in
          emit item_ctx "typed-value" pos
            [ a pos vd.val_name.txt;
              s_ pos (type_string item_ctx.env vd.val_val.Types.val_type) ]
      | Typedtree.Tsig_type (_, tds) -> List.iter (emit_type_decl item_ctx) tds
      | _ -> ());
      ctx.out <- item_ctx.out)
    signature.sig_items

(** Facts for one archive's typed annotations. *)
let of_annots ~path ~env (annots : Cmt_format.binary_annots) =
  let ctx = { path; env; out = [] } in
  (match annots with
  | Cmt_format.Implementation str -> structure_facts ctx str
  | Cmt_format.Interface signature -> signature_facts ctx signature
  | _ -> ());
  List.rev ctx.out

(* --- adapter -------------------------------------------------------- *)

let of_cmt ~fallback (infos : Cmt_format.cmt_infos) =
  let path = source_path ~fallback infos in
  let unit_fact =
    let pos = pos0 in
    Facts.make ~kind:"typed-unit" ~path ~pos
      ~payload:[ a pos infos.cmt_modname; s_ pos path ]
  in
  unit_fact :: of_annots ~path ~env:infos.cmt_initial_env infos.cmt_annots

let of_archive path =
  match Cmt_format.read path with
  | _, Some infos -> of_cmt ~fallback:path infos
  | _, None -> []

(** The adapter descriptor: .cmt/.cmti belong to it, the declared depth is
    typed (p1), and the extractor reads the archive rather than source. *)
let adapter : Adapter.t =
  {
    name = "typedtree";
    depth = Adapter.Typed;
    belongs =
      (fun ~convention ~path ->
        convention = "ocaml-dune"
        && (Filename.check_suffix path ".cmt"
           || Filename.check_suffix path ".cmti"));
    extract = (fun ~path _src -> of_archive path);
  }

(** Typed facts under [dir], files in sorted path order. [depth] is the
    requirement computed from the active rules: anything below typed pays
    nothing, which is what makes p1 opt-in (docs/adapters.borg,
    typedtree-layer). Paths are reported relative to [dir]. *)
let collect ~depth dir =
  if not (Adapter.enabled ~needed:depth adapter) then []
  else
    Util.find_cmt_files dir
    |> List.concat_map (fun archive ->
           Adapter.run adapter ~path:archive ""
           |> List.map (fun (f : Facts.fact) ->
                  { f with Facts.path = Util.relative_to dir f.Facts.path }))
