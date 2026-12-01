(** The orchestration half of borge 1.0 is deleted, not hidden: these
    command names are absent by contract (docs/cli.borg, absent-commands;
    docs/architecture.borg, deletion-contract). Asking for one is a usage
    error that names the decision record instead of answering "unknown
    command". *)

let names =
  [ "plan"; "make"; "execute"; "generate"; "review"; "commit"; "abort";
    "merge"; "merge-queue"; "inbox"; "issue"; "log"; "diff"; "undo" ]

let deprecation_doc = "../borge/docs/orchestration-deprecation.borg"

(** The command word in [argv], when it is one of the absent names. Flags
    before the command word are left to cmdliner, which owns their
    syntax. *)
let of_argv argv =
  let command_word i =
    if i >= Array.length argv then None
    else
      let arg = argv.(i) in
      if String.length arg > 0 && arg.[0] = '-' then None else Some arg
  in
  match command_word 1 with
  | Some name when List.mem name names -> Some name
  | _ -> None
