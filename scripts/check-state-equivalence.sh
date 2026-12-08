#!/usr/bin/env bash
set -euo pipefail

repo=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
default_base=a906596d18bc1b81526988829338f2dcc5e1a323
base=${1:-$default_base}
build=$(mktemp -d "${TMPDIR:-/tmp}/php-state-equivalence.XXXXXXXX")
trap 'rm -rf -- "$build"' EXIT
mkdir "$build/baseline" "$build/baseline-objects" "$build/current-objects"
git -C "$repo" archive "$base" | tar -x -C "$build/baseline"
for version in baseline current; do
  source_repo="$repo"
  [[ "$version" == baseline ]] && source_repo="$build/baseline"
  (
    cd "$source_repo"
    cabal build -j1 lib:php-parser
    cabal exec -- ghc -v0 -O0 -Wall -Werror -XGHC2021 -XLambdaCase -XOverloadedStrings \
      -package=php-parser -itest -outputdir "$build/$version-objects" \
      -o "$build/$version-check" "$repo/test/StateCharacterization.hs"
    "$build/$version-check" > "$build/$version.txt"
  )
done
exceptions=/dev/null
if [[ "$base" == "$default_base" && -f "$repo/test/state-equivalence-exceptions.tsv" ]]; then
  exceptions="$repo/test/state-equivalence-exceptions.tsv"
fi
python3 - "$build/baseline.txt" "$build/current.txt" "$exceptions" <<'PY'
from hashlib import sha256
from itertools import zip_longest
from pathlib import Path
import re
import sys

before, after, exceptions = (Path(path).read_text().splitlines() for path in sys.argv[1:])
expected = {}
for row in exceptions:
    if not row or row.startswith("#"):
        continue
    old_hash, new_hash, source, reason = row.split("\t")
    key = (old_hash, new_hash, source)
    if key in expected or not reason:
        sys.exit(f"FAIL: duplicate or unexplained exception: {row}")
    expected[key] = reason

source_pattern = re.compile(r'^\(("(?:[^"\\]|\\.)*"),')

def signature(line):
    return sha256(line.encode()).hexdigest()

errors = approved = 0
for index, (old, new) in enumerate(zip_longest(before, after), 1):
    if old == new:
        continue
    old_source = source_pattern.match(old or "")
    new_source = source_pattern.match(new or "")
    if not old_source or not new_source or old_source[1] != new_source[1]:
        errors += 1
        print(f"FAIL record {index}: source or corpus changed", file=sys.stderr)
        continue
    source = old_source[1]
    delta = (signature(old), signature(new), source)
    if delta in expected:
        print(f"Expected change: {expected.pop(delta)}: {source}")
        approved += 1
    else:
        errors += 1
        print(f"FAIL record {index}: {source}", file=sys.stderr)
        print("\t".join(delta), file=sys.stderr)
        print(f"  was {old[old_source.end():][:300]}", file=sys.stderr)
        print(f"  now {new[new_source.end():][:300]}", file=sys.stderr)

for _, _, source in expected:
    print(f"FAIL: stale exception: {source}", file=sys.stderr)
if errors or expected:
    sys.exit(1)
print(after[-1])
print(f"PASS: annotated ASTs, printer output, acceptance and diagnostics match, "
      f"apart from {approved} documented changes.")
PY
