#!/bin/bash
# run.sh FILE [N]: run a script through the reference fsp (file mode), show the last N interesting lines
FSP=/Users/maxrapp/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp
f=$1; n=${2:-12}
( FSP_MACHINE=0 $FSP -ascii -c "$f" > "${f%.fsp}.out" 2>&1 < /dev/null & p=$!; ( sleep 8; kill $p 2>/dev/null && echo "KILLED after 8s" ) & w=$!; wait $p 2>/dev/null; kill $w 2>/dev/null )
echo "=== $f"
grep -vE "^\s*$|Natural language|^\s+(we need|consider|by |done|\.\.\.|and |assume|trivial|we must|let )" "${f%.fsp}.out" | grep -vE "^fsp <|Welcome|To get help" | tail -$n | cut -c1-220
