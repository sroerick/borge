(** The adapter contract (docs/adapters.borg, contract).

    An adapter is three things: a predicate (does this project/file
    belong to me -- the root spec's [(convention NAME)] declaration plus
    a file extension), an extractor (file contents -> fact list), and a
    declared depth -- parse (p0) or typed (p1) -- advertised so the rule
    layer can request depth per rule.

    An adapter never writes anything. It observes, it emits facts, that
    is all. A failing adapter degrades to zero facts plus an advisory
    note; it never aborts the pipeline. *)

type depth = Parse | Typed

let string_of_depth = function Parse -> "p0" | Typed -> "p1"

let depth_rank = function Parse -> 0 | Typed -> 1

type t = {
  name : string;
  depth : depth;
  belongs : convention:string -> path:string -> bool;
  extract : path:string -> string -> Borge_facts.Facts.fact list;
}

(** [enabled ~needed t] is whether the rule layer's computed requirement
    [needed] asks for [t]'s declared depth. Parse-depth adapters run on
    every run; typed-depth adapters run only when at least one active
    rule declares p1, so a p0 run pays no p1 cost (docs/adapters.borg,
    typedtree-layer). *)
let enabled ~needed (t : t) = depth_rank t.depth <= depth_rank needed

let degrade path name exn =
  Printf.eprintf "advisory: %s: %s adapter failed: %s (zero facts for this file)\n"
    path name (Printexc.to_string exn);
  []

(** [run t ~path src] is [t]'s facts for one file's contents. A failure
    degrades that file to zero facts plus an advisory. *)
let run t ~path src =
  match t.extract ~path src with
  | facts -> facts
  | exception exn -> degrade path t.name exn

(** [run_file t path] reads [path] and runs [t] over it. *)
let run_file t path =
  match Util.read_file path with
  | src -> run t ~path src
  | exception exn -> degrade path t.name exn
