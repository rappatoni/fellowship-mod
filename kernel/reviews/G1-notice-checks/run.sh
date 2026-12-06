#!/bin/bash
# run.sh FILE.fsp [N]: run a script through this checkout's reference fsp (file mode) and show
# the last N lines that matter.  File mode stops at the first refusal.  stdin must be /dev/null:
# otherwise fsp goes on reading stdin after the file ends.
here=$(cd "$(dirname "$0")" && pwd)
FSP=$here/../../../wrap/fellowship/fsp
f=$1; n=${2:-8}
out=$(mktemp)
( FSP_MACHINE=0 "$FSP" -ascii -c "$f" > "$out" 2>&1 < /dev/null & p=$!
  ( sleep 10; kill $p 2>/dev/null && echo "KILLED after 10 s" ) & w=$!
  wait $p 2>/dev/null; kill $w 2>/dev/null )
echo "=== $f"
grep -vE "^\s*$|Natural language|^\s+(we need|consider|by |done|\.\.\.|and |assume|trivial|we must|let |we proved|<\?\?\?|absurd|\?\?\?>)" "$out" \
  | grep -vE "^fsp <|Welcome|To get help" | tail -"$n" | cut -c1-220
rm -f "$out"
