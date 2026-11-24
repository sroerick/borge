#!/usr/bin/env bash
# Language-compat acceptance (docs/sexp.borg): borge 1.0 and borge 2.0 must
# produce byte-identical canonical output for every .borg file.
set -u
OLD="${BORGE_OLD:-$HOME/.local/share/borge/oracle/borge-0.1.0}"
NEW="${BORGE_NEW:-_build/default/bin/borge.exe}"
if [ ! -x "$OLD" ]; then
  echo "compat-fmt: 1.0 oracle not found at $OLD" >&2
  exit 2
fi
dirs=("$@")
[ ${#dirs[@]} -eq 0 ] && dirs=(.)
fail=0; n=0
for dir in "${dirs[@]}"; do
  while IFS= read -r f; do
    n=$((n+1))
    if ! diff -q <("$OLD" print "$f" 2>/dev/null) <("$NEW" print "$f" 2>/dev/null) >/dev/null; then
      echo "DIFF: $f"
      diff <("$OLD" print "$f" 2>/dev/null) <("$NEW" print "$f" 2>/dev/null) | head -20
      fail=$((fail+1))
    fi
  done < <(find "$dir" \( -name _build -o -name .git \) -prune -o -name '*.borg' -print | sort)
done
echo "compat-fmt: $n files compared, $fail differing"
[ "$fail" -eq 0 ]
