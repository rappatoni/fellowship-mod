#!/bin/zsh -l
# P37 conditions: the implementer's verification on the Mac Mini.
I=$HOME/Work/Uni/fellowship-mod-kernel; cd $I
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE ACDC_AUDIT_MEMORY_MB ACDC_AUDIT_MAX_NODES ACDC_AUDIT_TIMEOUT
export ACDC_FSP=$I/wrap/fellowship/fsp
V=$I/.venv; L=$I/bench-out/p37c; rm -rf $L; mkdir -p $L
log() { echo "$(date +%T) $*" >> $L/progress.txt }
log start
( make kernel 2>&1 | tail -2; make kernel-check 2>&1 | tail -12; echo "kernel-check exit $?" ) > $L/kernel-check.log 2>&1
log kernel-check
# the benchmarks first, nothing beside them
$V/bin/python bench/kernel-2026-12/m5_bench.py $L/bench.jsonl --runs 3 --ks 9 > $L/bench.log 2>&1
$V/bin/python bench/kernel-2026-12/m7_bench.py > $L/m7-bench.log 2>&1
log bench
# the reviewer's two theorems through a session with the audit on, and the plain one
for c in renamed nested plain; do
  rm -rf $L/audit-$c; mkdir -p $L/audit-$c
  ACDC_AUDIT_DIR=$L/audit-$c $V/bin/python kernel/reviews/P37-review-checks/audit_live.py $c > $L/audit-live-$c.log 2>&1
done
log audit
# the three wrong kernels of G6, the third on the new leaf rule (kernel/tools/wrong_kernels)
( zsh kernel/tools/wrong_kernels/run.sh $L/three; echo "run: exit $?" ) > $L/three-run.log 2>&1
for f in $L/three/*-baseline.log $L/three/*-mutant.log; do echo "$(basename $f): $(grep -E 'kernel:|shadow mismatches|AssertionError|verdict' $f | cut -c1-160 | tr '\n' ';')"; done > $L/three.out
log three
# the wrong engine of G5: a named axiom or moxia closes its goal whatever the name states
W=$L/engine; rm -rf $W; mkdir -p $W; tar -cf - --exclude target kernel | tar -xf - -C $W
$V/bin/python - $W <<'PY'
import sys
p = sys.argv[1] + "/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if same(p)? => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
print("engine mutation sites:", s.count(old))
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
PY
( cd $W/kernel/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $W/wheel 2>&1 | tail -2 )
mkdir -p $W/site && ( cd $W/site && unzip -q -o ../wheel/*.whl )
PYTHONPATH=$W/site:$I $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/engine-wrong-step.log 2>&1
(PYTHONPATH=$W/site:$I $V/bin/python kernel/tools/random_steps.py --seeds 41000:41300 --out $L/engine-random.jsonl 2>&1 | tail -1) > $L/engine-random.log
($V/bin/python kernel/tools/random_steps.py --seeds 41000:41400 --out $L/random-right.jsonl 2>&1 | tail -1) > $L/random-right.log
log engine-random
# the suites, the slow tests included
$V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-default.log 2>&1
log suite-default
env ACDC_BACKEND=fellowship $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-fellowship.log 2>&1
log suite-fellowship
env ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-compare.jsonl ACDC_SHADOW_STATS=$L/stats-compare.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-compare.log 2>&1
log suite-compare
env PYTHONPATH=$W/site:$I ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-engine.jsonl ACDC_SHADOW_STATS=$L/stats-engine.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-engine.log 2>&1
log suite-engine
for f in default fellowship compare engine; do tail -1 $L/suite-$f.log > $L/last-$f.txt; grep -E "^(FAILED|ERROR)" $L/suite-$f.log | sed "s/ - .*//" | sort > $L/failed-$f.txt; done
# all scripts on both routes
$V/bin/python kernel/tools/script_sweep.py $L/script-sweep.jsonl --jobs 8 > $L/script-sweep.log 2>&1
log sweep
# the hand-made wrong checkers; the mutation run of the sameness test
( cd kernel && PYO3_PYTHON=$V/bin/python $V/bin/python tools/hand_mutants.py ) > $L/hand-mutants.log 2>&1
( cd kernel && PYO3_PYTHON=$V/bin/python cargo mutants -p aida-kernel -f crates/aida-kernel/src/alpha.rs -j 4 --timeout 60 --output $L/mutation 2>&1 | tail -8 ) > $L/mutants-alpha.log 2>&1
log done
