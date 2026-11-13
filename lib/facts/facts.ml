(** The fact layer: one fact shape, a store, and a compact serializer.

    Every fact is a borge sexp of the shape

      (kind "path" (line N) (col N) payload...)

    so the fact stream is itself a parseable borge artifact
    (docs/facts.borg). *)

open Borge_lang

type fact = {
  kind : string;
  path : string;              (** source file, relative to project root *)
  pos : Ast.pos;
  payload : Ast.sexp list;
}

let make ~kind ~path ~pos ~payload = { kind; path; pos; payload }

(* Compact single-line rendering: one fact is one form on one line. *)
let rec compact = function
  | Ast.Atom (_, s) -> s
  | Ast.String (_, sv) -> Print.string_of_string_value sv
  | Ast.List (_, children) ->
      "(" ^ String.concat " " (List.map compact children) ^ ")"

let atom pos s = Ast.Atom (pos, s)
let string_ pos v = Ast.String (pos, Ast.Quoted { q_content = v })
let list pos xs = Ast.List (pos, xs)

let sexp_of_fact f =
  let p = f.pos in
  list p
    ([ atom p f.kind;
       string_ p f.path;
       list p [ atom p "line"; atom p (string_of_int p.line) ];
       list p [ atom p "col"; atom p (string_of_int p.col) ] ]
    @ f.payload)

let to_string f = compact (sexp_of_fact f)

(* --- store ---------------------------------------------------------- *)

type t = { mutable items : fact list }

let create () = { items = [] }
let add t f = t.items <- f :: t.items
let all t = List.rev t.items
let count t = List.length t.items
let by_kind t kind = List.filter (fun f -> f.kind = kind) (all t)
let by_path t path = List.filter (fun f -> f.path = path) (all t)
let fold t acc f = List.fold_left f acc (all t)
