#!/usr/bin/env bash
# RacketScript tests of Scheme+ : each NN-*.rkt of this directory is run by Racket (the expected output) , compiled to
# JavaScript by racks (RacketScript) and run by node ; the two outputs are compared.
# The output of a program is what it prints after its line "### start" (the SRFI-105 reader prints the code it reads
# before).
# Usage : ./run.sh [test.rkt ...]      (all the tests by default)
# Needs : racketscript (raco pkg install racketscript) , node.
# The JavaScript files are written in a temporary directory , removed at the end (set KEEP=1 to keep it).
# racks is called with --scheme-numbers (exact integers and rationals) ; set SCHEME_NUMBERS=0 for the numbers of
# JavaScript (floats).
# racks writes the JavaScript of the modules of Scheme+ next to its build directory (the path relative to this
# directory , ../../ ) : the build directory is $TMP/out/js , so they land in $TMP/out , inside the temporary
# directory.

set -u
cd "$(dirname "$0")"

RACKS=${RACKS:-$(command -v racks || ls ~/.local/share/racket/*/bin/racks 2>/dev/null | tail -1)}
if [ -z "$RACKS" ] || [ ! -x "$RACKS" ]; then
  echo "racks not found : raco pkg install racketscript (or set RACKS)" >&2
  exit 2
fi
command -v node >/dev/null || { echo "node not found" >&2; exit 2; }

TMP=$(mktemp -d)
[ "${KEEP:-0}" = 1 ] && echo "temporary directory kept : $TMP" || trap 'rm -rf "$TMP"' EXIT

output-after-start () { sed -n '/^### start$/,$p' | tail -n +2; }

numbers=(--scheme-numbers)
[ "${SCHEME_NUMBERS:-1}" = 0 ] && numbers=()

tests=("$@")
[ ${#tests[@]} = 0 ] && tests=([0-9][0-9]-*.rkt)

pass=0 ; fail=0
for t in "${tests[@]}"; do
  name=$(basename "$t" .rkt)
  build="$TMP/$name/out/js"
  mkdir -p "$build"
  start=$(date +%s)
  racket "$t" 2>&1 | output-after-start > "$TMP/$name/expected.txt"
  if ! "$RACKS" "${numbers[@]}" -d "$build" "$t" > "$TMP/$name/racks.log" 2>&1; then
    result="FAIL (racks : compilation stopped after $(grep '^\[info\]\[il\]' "$TMP/$name/racks.log" | tail -1 | cut -c11-))"
  else
    node "$build/modules/$name.rkt.js" > "$TMP/$name/node.txt" 2>&1
    output-after-start < "$TMP/$name/node.txt" > "$TMP/$name/got.txt"
    if diff -q "$TMP/$name/expected.txt" "$TMP/$name/got.txt" >/dev/null && [ -s "$TMP/$name/expected.txt" ]; then
      result="ok"
    else
      error=$(grep -a -m1 -E '^[A-Za-z]*Error' "$TMP/$name/node.txt" | cut -c1-100)
      result="FAIL (node : ${error:-different output})"
    fi
  fi
  [ "$result" = ok ] && pass=$((pass + 1)) || fail=$((fail + 1))
  printf '%-20s %-90s %3ss\n' "$name" "$result" $(( $(date +%s) - start ))
  if [ "$result" = "FAIL (node : different output)" ]; then
    diff "$TMP/$name/expected.txt" "$TMP/$name/got.txt" | sed 's/^/    /'
  fi
done
echo "$pass passed , $fail failed"
[ $fail = 0 ]
