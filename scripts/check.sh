#!/usr/bin/env bash
# Deployment gate: install target, tests, spec lint/check, and the live
# language-compat diff against the borge 1.0 oracle when it is present.
set -euo pipefail
cd "$(dirname "$0")/.."
bin=_build/default/bin/borge.exe

# --root . keeps the gate on borge's own dune project when this tree lives
# inside the wyo monorepo, whose root dune project excludes borge/.
dune build --root . @install
dune runtest --root . --force

"$bin" lint .
"$bin" check . > /dev/null

old="${BORGE_OLD:-$HOME/.local/share/borge/oracle/borge-0.1.0}"
if [ -x "$old" ]; then
  BORGE_OLD="$old" ./scripts/compat-fmt.sh .
else
  echo "compat: oracle binary not found, skipping live diff"
fi
echo "check: ok"
