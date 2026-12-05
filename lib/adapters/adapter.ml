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

(** [select ~needed ~convention ~path adapters] returns the adapters in
    [adapters] whose depth is requested by [needed] and whose predicate
    claims [(convention, path)]. *)
let select ~needed ~convention ~path adapters =
  List.filter
    (fun (t : t) -> enabled ~needed t && t.belongs ~convention ~path)
    adapters

(** True iff [s] is a non-empty bare Borge symbol that round-trips through
    [Borge_lang.Lexer]. *)
let is_valid_atom s =
  let n = String.length s in
  if n = 0 then false
  else
    let rec go i =
      if i >= n then true
      else Borge_lang.Lexer.is_symbol_char s.[i] && go (i + 1)
    in
    go 0

let atom_or_string pos s =
  if is_valid_atom s then Borge_facts.Facts.atom pos s
  else Borge_facts.Facts.string_ pos s

(** Flatten multi-line text (e.g. printed type signatures) onto one line so
    each fact remains a single-line sexp (docs/facts.borg, fact-shape). *)
let flatten_line s =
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

let compare_fact (x : Borge_facts.Facts.fact) (y : Borge_facts.Facts.fact) =
  let c = String.compare x.path y.path in
  if c <> 0 then c
  else
    let c = compare x.pos.line y.pos.line in
    if c <> 0 then c
    else
      let c = compare x.pos.col y.pos.col in
      if c <> 0 then c
      else
        let c = compare x.pos.offset y.pos.offset in
        if c <> 0 then c
        else
          let c = String.compare x.kind y.kind in
          if c <> 0 then c
          else
            String.compare
              (Borge_facts.Facts.to_string x)
              (Borge_facts.Facts.to_string y)

(** Canonical deterministic ordering: sorted by path, then source position,
    then kind and rendered form. *)
let sort_facts facts = List.sort compare_fact facts

(** Drain [ic] (stdout) and [ec] (stderr) concurrently using [Unix.select]
    so a sidecar emitting >64 KiB to stderr never blocks on a full pipe
    buffer while we wait for stdout. *)
let drain_stdout_stderr ic ec =
  let out_fd = Unix.descr_of_in_channel ic in
  let err_fd = Unix.descr_of_in_channel ec in
  let out_buf = Buffer.create 4096 in
  let err_buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec loop = function
    | [] -> ()
    | fds ->
        let readable =
          try
            let r, _, _ = Unix.select fds [] [] (-1.0) in
            r
          with Unix.Unix_error (Unix.EINTR, _, _) -> []
        in
        let still_open =
          List.filter
            (fun fd ->
              if not (List.mem fd readable) then true
              else
                let rec do_read () =
                  match Unix.read fd chunk 0 4096 with
                  | 0 -> false
                  | n ->
                      let buf = if fd = out_fd then out_buf else err_buf in
                      Buffer.add_subbytes buf chunk 0 n;
                      true
                  | exception Unix.Unix_error (Unix.EINTR, _, _) -> do_read ()
                in
                do_read ())
            fds
        in
        loop still_open
  in
  loop [ out_fd; err_fd ];
  (Buffer.contents out_buf, Buffer.contents err_buf)

(** Invoke an external read-only toolchain/sidecar command directly without
    shell interpolation, feeding its stdout to [t.extract]. Any spawn error,
    non-zero exit status, or parse failure degrades to zero facts plus an
    advisory. *)
let run_sidecar t ~cmd ~args ~path =
  let exec () =
    let env = Unix.environment () in
    let argv = Array.of_list (cmd :: args) in
    let ((ic, oc, ec) as proc) = Unix.open_process_args_full cmd argv env in
    let closed = ref false in
    let close_proc () =
      closed := true;
      Unix.close_process_full proc
    in
    Fun.protect
      ~finally:(fun () ->
        if not !closed then (try ignore (close_proc ()) with _ -> ()))
      (fun () ->
        close_out_noerr oc;
        let stdout, stderr = drain_stdout_stderr ic ec in
        match close_proc () with
        | Unix.WEXITED 0 -> t.extract ~path stdout
        | Unix.WEXITED code ->
            let detail = String.trim stderr in
            let msg =
              if detail = "" then Printf.sprintf "%s exited with code %d" cmd code
              else Printf.sprintf "%s exited with code %d: %s" cmd code detail
            in
            failwith msg
        | Unix.WSIGNALED s ->
            failwith (Printf.sprintf "%s killed by signal %d" cmd s)
        | Unix.WSTOPPED s ->
            failwith (Printf.sprintf "%s stopped by signal %d" cmd s))
  in
  match exec () with
  | facts -> facts
  | exception exn -> degrade path t.name exn
