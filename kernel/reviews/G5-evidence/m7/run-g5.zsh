#!/bin/zsh -l
set -u
cd ~/Work/Uni/fellowship-mod-kernel || exit 1
export PATH="$HOME/.cargo/bin:/opt/homebrew/bin:$PATH" ACDC_FSP="$PWD/wrap/fellowship/fsp"
O="$PWD/bench-out/g5-final"
P=.venv/bin/python
export ACDC_PARSER=lark ACDC_TYPECHECK_ROUTE=replay PYTHONDONTWRITEBYTECODE=1
record() {
    local label=$1
    shift
    date -u "+%FT%TZ start $label" >> "$O/jobs.log"
    uptime >> "$O/load.log"
    /usr/bin/time -p "$@" > "$O/$label.log" 2>&1
    local rc=$?
    date -u "+%FT%TZ end $label $rc" >> "$O/jobs.log"
}
{
  sw_vers
  uname -m
  sysctl -n machdep.cpu.brand_string
  $P -V
  cargo -V
  rustc -V
  $P -m pytest --version
  shasum -a 256 wrap/fellowship/fsp kernel/target/release/aida-kernel .venv/lib/python3.12/site-packages/aida_kernel/*.so
  cat kernel/target/.aida-sources-{module,cli}.sha256
} > "$O/machine.log"
record parse-probe $P bench-out/m6/raw.py 'lk.|declare A : bool.|theorem minimal : (A).|theorem all : (A).|machine quiet on.|theorem t : (A).|axiom.|theorem all : (A).|theorem minimal : (A).|machine quiet off.|idtac.'
record certificates $P kernel/reviews/G4-conditions/adversarial_table.py kernel/target/release/aida-kernel "$O/certificates.md"
record replay-committed $P kernel/tools/replay_engine.py --out "$O/replay-committed.jsonl"
record step-timings $P bench/kernel-2026-12/m7_bench.py "$O/step-timings.jsonl" --runs 5
record declaration-timings env ACDC_SHADOW_LOG="$O/declaration-mismatch.jsonl" $P bench/kernel-2026-12/m6_bench.py "$O/declaration-timings.jsonl" --runs 5
record perf make -o install test-perf
record kernel-full env ACDC_BACKEND=kernel ACDC_SHADOW_LOG="$O/kernel-mismatch.jsonl" make -o install test-all
record shadow-full env ACDC_BACKEND=shadow ACDC_SHADOW_LOG="$O/shadow-mismatch.jsonl" ACDC_SHADOW_STATS="$O/shadow-stats.jsonl" make -o install test-all
record fellowship-full env ACDC_BACKEND=fellowship ACDC_SHADOW_LOG="$O/fellowship-mismatch.jsonl" make -o install test-all
for i in 1 2 3 4 5; do
    for b in fellowship kernel; do
        record "time-$b-$i" env ACDC_BACKEND=$b ACDC_SHADOW_LOG="$O/time-$b-$i-mismatch.jsonl" make -o install test
    done
done
record replay-full $P kernel/tools/replay_engine.py kernel/corpus-full/traces --out "$O/replay-full.jsonl"
record random $P kernel/tools/random_steps.py --seeds 0:5000 --out "$O/random.jsonl"
record scripts $P kernel/tools/script_sweep.py "$O/scripts.jsonl" --jobs 6
record typecheck env ACDC_BACKEND=fellowship $P kernel/tools/typecheck_sweep.py "$O/typecheck.jsonl" --jobs 8
record routes env ACDC_BACKEND=shadow ACDC_SHADOW_LOG="$O/routes-mismatch.jsonl" $P kernel/tools/route_mutants.py "$O/routes.jsonl" --jobs 8 --lk-in-lj
record module-checks $P kernel/reviews/G4-review-checks/module_checks.py
date -u "+%FT%TZ queue finished" >> "$O/jobs.log"
