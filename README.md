# borge 2

*a fact store over code and specs, with rules as queries*

Borge 2 keeps borge 1.0's spec language and drops the harness. One
pipeline: adapters emit facts, the store holds them, every check is a
query over both spec facts and code facts. Deterministic, read-only,
CI-shaped. This tree is the 2.0 cut: it replaced the 1.0 engine, and
the 1.0 binary is preserved as the language-compat oracle.

See `AGENTS.md` for the build discipline.

## What Borge is

A Borge project is a tree of `.borg` files: S-expression spec books that
declare what the project is supposed to be. A small set of adapters
parses those books and the surrounding OCaml sources and emits *facts* —
flat, positioned S-expressions such as `(section ...)`,
`(module-binding ...)`, `(inline-edge ...)`, `(comment ...)`. The fact
store is the whole world model; nothing downstream looks at source text.

Checks are *rules*: queries over the store that return issues. `lint`,
`drift`, `check` and `stats` are just selections over the same rule set,
so a rule cannot disagree with another command about what the project
looks like. Borge never writes source (except `fmt`/`normalize` over
`.borg` files) and never reads git history (except
`comment-integrity`), so it is safe in CI and cheap to run anywhere.

The design of record lives in `docs/`: `docs/sexp.borg` (the spec
language), `docs/facts.borg` (the fact vocabulary), `docs/rules.borg`
(the rules), `docs/cli.borg` (the command surface),
`docs/architecture.borg` (why the harness is gone).

## Install (development)

Requires OCaml >= 5.2 and dune >= 3.17.

```sh
opam install . --deps-only --with-test
dune build @install
_build/install/default/bin/borge --help
```

From the repository root (the tree that contains `borge/`, `tuna/`,
`erde/`):

```sh
dune build --root borge
sh borge/scripts/check.sh
```

The binary installs as `borge`.

## Quickstart

```sh
# 1. Validate the structure of one spec book.
borge parse docs/cli.borg

# 2. See what the store knows, filtered to spec facts.
borge facts --kind section

# 3. Ask the rules what is wrong.
borge check            # everything applicable
borge lint             # spec-only rules
borge drift            # spec-versus-code rules

# 4. Read the roll-up.
borge stats
borge report
```

Exit codes are uniform: `0` clean, `1` issues found, `2` usage error.

## The `.borg` grammar

S-expressions over three node kinds, each carrying a source position:

- atom — bare token; avoids whitespace, parens and string delimiters
- quoted string — `"..."` with backslash escapes
- verbatim string — `(| ... |)`, newlines preserved, no escaping,
  nested by a depth counter

Comments are first-class AST material and nest: a plain `(* ... *)`
machine note, and an annotated `(* author type (|...|) *)` carrying
authorship and a comment type. There are no line comments.

A spec book is a `(project NAME ...)` form containing `(doc ...)`,
`(section ...)` and `(subsection ...)` nodes. Sections may declare
`(status S)`, `(execution (scope S) (kind code|test) (depends "..."))`,
`(verify (test "..."))`, `(no-inline)`, and `(exports ...)`. The status
vocabulary is `planned`, `in-progress`, `partial`, `implemented`,
`verified`, `needs-review`, `deprecated`.

Books compose by inlining: a section may name another book, and the
resulting tree must have exactly one root with every `.borg` file either
inlined or explicitly `(no-inline)`. Language compatibility with borge
1.0 is a hard requirement in both directions.

## Fact store

Every fact is one S-expression in the canonical printer's shape:

```
(KIND PATH (line LINE) (col COL) PAYLOAD...)
```

Positions always come from the parser or front-end that produced the
fact, never inferred. Because the facts are printed by the canonical
printer, `borge facts` output is itself a parseable Borge artifact: it
round-trips through the same parser and composes with specs. Anything a
rule knows, `facts` can show a human or another tool.

Spec facts include `section`, `subsection`, `status-value`,
`inline-edge`, `comment`, `convention` and `exports`. OCaml facts come
from compiler-libs parsetrees: `module-binding`, `value-binding`,
`type-decl`, `exception-decl`, `module-decl`, and dune facts describe
library stanzas and the files they claim. See `docs/facts.borg`.

## CLI reference

Every command takes the project root (default `.`) and understands
`--json` where a flag is listed; `--json` output is one stable JSON
object per command.

- `parse [FILE]` — parse a `.borg` file and validate its structure;
  `--json` available.
- `balance [FILE]` — check structural balance (parens, strings,
  comments) without building the tree; `--json` available.
- `facts [PATH]` — emit the full fact stream as Borge S-expressions, one
  fact per form in deterministic order; `--kind K` filters by fact kind.
  This is the public face of the store.
- `check` — run every applicable rule pack, print issues grouped by
  severity, exit 1 on errors; `--rule ID` runs a single rule; `--json`
  available.
- `lint` — spec-only rules (the 1.0 lint half, minus phases and agents);
  `--json` available.
- `drift` — the spec-versus-code join only: `module-has-spec`,
  `surface-drift`, `orphan-source`, `export-has-doc`; `--json`
  available.
- `book print` / `book export` — print the codebase as a paginated PDF
  book (needs TeX, so not part of the gate), or export the same
  projection as a deterministic JSON artifact.
- `stats` — projection over the store (modules, bindings, sections by
  status, comments); cannot fail a build; `--json` available.
- `report` — status roll-up over the spec tree; `--json` available.
- `status render` / `status check` — derive or check rendered statuses
  on executable leaves (pure derivation; write with `render`).
- `fmt [FILE]` — format a `.borg` file to canonical indentation; the
  only command that writes files, and it only writes `.borg` files.
- `normalize` — run `fmt` over every `.borg` file in the tree in place.
- `print [FILE]` — parse and re-print a `.borg` file (no write).
- `nodes [FILE]` — enumerate every AST node in a `.borg` file.
- `inline` — show the inline tree for a Borge project.
- `version` — print the Borge version.

Balance, parse, fmt, normalize, inline, nodes, print, version and book
are ported from 1.0 with behavior unchanged.

## Built-in rules

A rule has an id, a severity (`error` or `warning`), a fact depth
(`p0`/`p1`) and a function from the fact store to issues. An issue
carries a message, a path and a position. `check` runs every rule whose
depth the available adapters satisfy, and exits 1 iff any
error-severity issue exists.

Spec rules (`lint`):

- `orphan-section` — a section with no status, or a status outside the
  vocabulary. A top-level section with no status of its own inherits the
  project status.
- `inline-tree-integrity` — every `.borg` is either inlined from a
  parent or explicitly `(no-inline)`; exactly one root.
- `execution-contract` — an executable node is a leaf within its own
  canonical file, declares exactly one execution with a nonempty scope
  and `kind code|test`, has its own nonempty `verify`, and has no
  duplicate `depends` values. Readiness, scheduling and execution state
  are deliberately outside Borge.
- `comment-integrity` — annotated comments whose edits have unknown
  authorship versus the git baseline; the only rule allowed to read git
  history.
- `project-has-readme` — every project root carries a `README.md`
  (warning severity).

OCaml drift rules (`drift`, all `p0`):

- `module-has-spec` — every module bound in a `(library ...)` stanza has
  a spec section mentioning it, and spec sections mentioning no module
  are reported in the other direction.
- `surface-drift` — `.mli` surface versus the spec section's declared
  exports; exported-but-unspec'd and spec'd-but-unexported are both
  drift.
- `orphan-source` — `.ml`/`.mli` not claimed by any dune stanza;
  ownership follows dune, including `(include_subdirs unqualified|lax)`.
- `export-has-doc` — interface-level value or type with neither an
  ocamldoc comment nor a referencing spec `(doc ...)`.
- `comment-integrity` (OCaml) — authorship annotations in `.ml` comments
  treated like spec comments.

User-defined `(rule ...)` stanzas in the project's own spec reuse the
same interface over fact kinds; see `docs/rules.borg`.

## Absent commands, contractually

Not present: plan, make, execute, generate, review, commit, abort,
merge, merge-queue, inbox, issue, log, diff, undo. Their absence is
deliberate and recorded in `docs/architecture.borg`
(deletion-contract); naming one on the command line is redirected to
`../borge/docs/orchestration-deprecation.borg`, decided 2026-10-26.
Borge describes and checks; it does not orchestrate.

## Gate

```sh
./scripts/check.sh
```

Runs the install build, the full test suite, `lint`, `check`, and the
live language-compat diff against the 1.0 binary when it is present.

## CI

`.github/workflows/ci.yml` runs `scripts/check.sh` on OCaml 5.2, the
declared lower bound. The language-compat diff is skipped when the
borge 1.0 oracle is not installed; `book print` is not part of the gate
because it needs TeX.

## License

See `LICENSE`.
