#!/bin/sh
# From the repository root, pass a fresh output directory and use the checkout's existing tools.
set -eu
out=$1
mkdir -p "$out"
out=$(cd "$out" && pwd)
export PATH="$HOME/.cargo/bin:/opt/homebrew/bin:$PATH"
export ACDC_FSP="$PWD/wrap/fellowship/fsp" ACDC_AUDIT=off ACDC_AUDIT_ISSUES=off
export ACDC_AUDIT_RATE_KERNEL=1 ACDC_AUDIT_IDLE=1 ACDC_BACKEND=fellowship
driver=kernel/reviews/G6-evidence/mutants
.venv/bin/python "$driver/build.py" "$out/modules" >"$out/build.log" 2>&1
for case_name in fresh delta equal; do
    for build in baseline mutant; do
        PYTHONPATH=$PWD
        if [ "$build" = mutant ]; then
            PYTHONPATH="$out/modules/$case_name/site:$PYTHONPATH"
        fi
        export PYTHONPATH
        export ACDC_SHADOW_LOG="$out/$case_name-$build-mismatch.jsonl"
        export ACDC_AUDIT_DIR="$out/$case_name-$build"
        .venv/bin/python "$driver/check.py" "$case_name" "$build" >"$out/$case_name-$build.log" 2>&1
    done
done
