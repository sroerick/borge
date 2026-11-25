<!-- nomia:generated release=0.2.0 digest=sha256:8a63eb47f455f5d83f8c07860d89418f4caef2959eb1fd97c8755712424bf551 inherit-root=true -->
<!-- Edit the reviewed nomia project source, not this generated file. -->

# Project instructions (borge/AGENTS.fragment.md)

# Borge 2 - Agent Instructions

You are implementing borge 2.0 from spec. The spec tree is
`borge.borg` + `docs/*.borg`. Read `docs/porting.borg` first: it gives
the build order and what not to port. The borge 1.0 oracle binary is
preserved at `~/.local/share/borge/oracle/borge-0.1.0`; it is the
language-compat oracle, and nothing installed from this tree may
overwrite it.

## Spec-first discipline

1. **No unspec'd code.** Every module needs a section in a `.borg`
   file before it is written. Sections `(status planned)` with
   detailed docs are design documents; implement them as written.
2. **Follow the build order** in `docs/porting.borg`. Do not skip
   ahead to later phases before earlier acceptance tests pass.
3. **Flip statuses as you go.** A section moves to
   `(status implemented)` in the same commit that makes its
   acceptance test pass.
4. **Port, don't reinvent.** Where `docs/porting.borg` says port,
   lift the 1.0 module and adapt it. Where it says do not port
   (orchestration, regex surface extraction), never bring it in.

## The gates, every loop

After any edit to a `.borg` file:

```sh
borge balance <file>   # structural check, run FIRST
borge parse <file>     # full syntax validation
borge fmt <file>       # canonical indentation
borge inline .           # inline tree still coherent
```

After any edit to OCaml code:

```sh
dune build
dune runtest
```

Language-compat acceptance (docs/sexp.borg): the 1.0 binary must
parse and fmt every `.borg` file here byte-identically to the 2.0
tool. Keep that diff empty.

## Hard constraints

- **Core never writes source code.** fmt on `.borg` files is the only
  file-writing operation. Anything else must pass the gates in
  `docs/generation.borg`.
- **No orchestration, ever.** No agents-as-concept, locks, phases,
  merge queues, inboxes, issue trackers, or git frontends
  (`docs/architecture.borg`, boundary tests and deletion contract).
- **Adapters are read-only.** Facts in, facts out. A failing adapter
  degrades to zero facts plus an advisory; it never aborts.
- **Determinism.** Same input tree, same output, same exit code,
  every time. Exit codes: 0 clean, 1 issues found, 2 usage error.

## Known gotchas (ported from 1.0 AGENTS.md)

- OCaml record field disambiguation: when record types share field
  names, annotate lambda params explicitly.
- `method` is a reserved OCaml keyword; avoid it as an identifier.
- Keep `lib/` modules explicitly named in dune `(modules ...)` lists
  rather than relying on directory-wide globs; `borge facts` and the
  drift rules reason in explicit module names.
