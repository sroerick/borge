# borge 2

*a fact store over code and specs, with rules as queries*

Borge 2 keeps borge 1.0's spec language and drops the harness. One
pipeline: adapters emit facts, the store holds them, every check is a
query over both spec facts and code facts. Deterministic, read-only,
CI-shaped. This tree is the 2.0 cut: it replaced the 1.0 engine, and
the 1.0 binary is preserved as the language-compat oracle.

See `AGENTS.md` for the build discipline.

## Install (development)

Requires OCaml >= 5.2 and dune >= 3.17.

```sh
opam install . --deps-only --with-test
dune build @install
_build/install/default/bin/borge --help
```

The binary installs as `borge`.

## Gate

```sh
./scripts/check.sh
```

Runs the install build, the full test suite, `lint`, `check`, and the
live language-compat diff against the 1.0 binary when it is present.

## CI

`.github/workflows/ci.yml` runs `scripts/check.sh` on OCaml 5.2, the declared
lower bound. The language-compat diff is skipped when the borge 1.0 oracle is
not installed; `book print` is not part of the gate because it needs TeX.
