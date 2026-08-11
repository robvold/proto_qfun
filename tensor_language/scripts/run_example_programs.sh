#!/usr/bin/env bash
# Run all .tl files in example_programs/ through the tensor-language parser.

set -uo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$ROOT"

shopt -s nullglob
files=(../example_programs/*.tl)

if ((${#files[@]} == 0)); then
  echo "No .tl files found in example_programs/" >&2
  exit 1
fi

passed=0
failed=0

for file in "${files[@]}"; do
  echo "=== $file ==="
  err="$(mktemp)"
  if cabal run -v0 tensor-language -- "$file" 2>"$err"; then
    if [[ -s "$err" ]]; then
      cat "$err" >&2
      echo "FAIL"
      ((failed++)) || true
    else
      echo "PASS"
      ((passed++)) || true
    fi
  else
    cat "$err" >&2
    echo "FAIL"
    ((failed++)) || true
  fi
  rm -f "$err"
  echo
done

echo "Results: $passed passed, $failed failed"

if ((failed > 0)); then
  exit 1
fi
