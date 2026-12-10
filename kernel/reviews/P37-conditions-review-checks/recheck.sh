#!/bin/zsh
# Plan item 37 conditions, the reviewer's recheck on a fresh archive of cab5451 (Mac Mini).
C=/tmp/p37c-fable; cd $C
I=$HOME/Work/Uni/fellowship-mod-kernel; V=$I/.venv; L=$C/logs
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE ACDC_AUDIT_MEMORY_MB ACDC_AUDIT_MAX_NODES ACDC_AUDIT_TIMEOUT
cp $I/wrap/fellowship/fsp wrap/fellowship/fsp
export ACDC_FSP=$C/wrap/fellowship/fsp
ln -sfn $V .venv
git init -q . && git add -A . > /dev/null 2>&1 && git -c user.name=review -c user.email=review@localhost commit -qm archive > /dev/null 2>&1
build() {
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $2/wheel 2>&1 | tail -1 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
wrongcopy() { rm -rf $1 && mkdir -p $1 && tar -cf - --exclude target kernel | tar -xf - -C $1 }
K=$C/kernel/target/release/aida-kernel
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -1
  cd kernel && cargo build --release -q 2>&1 | tail -2; cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c ) > $L/build-test.log 2>&1
build $C/kernel $C >> $L/build-test.log 2>&1
export PYTHONPATH=$C/site:$C
( $V/bin/python kernel/tools/check_adversarial.py $K 2>&1 | tail -6; echo "adversarial: exit $?"
  $V/bin/python kernel/tools/check_corpus.py $K kernel/corpus --log $L/corpus-full.log 2>&1 | tail -3 ) > $L/kernel-check.log 2>&1
$V/bin/pytest -q -p no:cacheprovider tests/test_audit_kernel.py tests/test_audit_process.py tests/test_backend_compare.py 2>&1 | tail -3 > $L/focused.log
# 1. the audit through a session: my two theorems of finding 1, a plain one, a difference below a conjunction
for c in plain renamed nested conj; do ACDC_AUDIT_DIR=$L/audit-live-$c $V/bin/python $L/audit_live.py $c > $L/audit-live-$c.log 2>&1; done
# 2. the wrong kernels of G6 with the implementer's runner; and a fourth of mine: alpha_eq always true
( unset PYTHONPATH; sh kernel/tools/wrong_kernels/run.sh $L/three > $L/three.out 2>&1; echo "run.sh exit $?" >> $L/three.out )
for f in $L/three/*-*.log; do echo "$(basename $f): $(grep -E 'kernel:|shadow mismatches|AssertionError|"verdict"' $f | cut -c1-160 | tr '\n' ';')"; done >> $L/three.out
wrongcopy /tmp/p37c-alpha
$V/bin/python - <<'PY'
p = "/tmp/p37c-alpha/kernel/crates/aida-kernel/src/alpha.rs"
s = open(p).read()
old = "    props(st, a, b, &mut Envs { left: Vec::new(), right: Vec::new(), depth: 0 })\n}"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "    let _ = props(st, a, b, &mut Envs { left: Vec::new(), right: Vec::new(), depth: 0 });\n    Ok(true)\n}"))
PY
build /tmp/p37c-alpha/kernel /tmp/p37c-alpha > $L/alpha-build.log 2>&1
mkdir -p $L/alpha
env PYTHONPATH=/tmp/p37c-alpha/site:$C ACDC_AUDIT=off ACDC_AUDIT_ISSUES=off ACDC_AUDIT_RATE_KERNEL=1 ACDC_AUDIT_IDLE=1 ACDC_BACKEND=fellowship \
  ACDC_SHADOW_LOG=$L/alpha/mismatch.jsonl ACDC_AUDIT_DIR=$L/alpha/audit $V/bin/python kernel/tools/wrong_kernels/check.py equal mutant > $L/alpha/equal-mutant.log 2>&1
echo "exit $?" >> $L/alpha/equal-mutant.log
# 3. the wrong engine of G5: random sequences, and the suite under the full comparison
wrongcopy /tmp/p37c-engine
$V/bin/python - <<'PY'
p = "/tmp/p37c-engine/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if same(p)? => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
PY
build /tmp/p37c-engine/kernel /tmp/p37c-engine > $L/engine-build.log 2>&1
PYTHONPATH=/tmp/p37c-engine/site:$C $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/engine-wrong-step.log 2>&1
(PYTHONPATH=/tmp/p37c-engine/site:$C $V/bin/python kernel/tools/random_steps.py --seeds 32000:32300 --out $L/engine-random.jsonl 2>&1 | tail -1) > $L/engine-random.log
($V/bin/python kernel/tools/random_steps.py --seeds 32000:32400 --out $L/random-right.jsonl 2>&1 | tail -1) > $L/random-right.log
date > $L/done1
$V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-default.log 2>&1
env ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-compare.jsonl ACDC_SHADOW_STATS=$L/stats-compare.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-compare.log 2>&1
env PYTHONPATH=/tmp/p37c-engine/site:$C ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-engine.jsonl ACDC_SHADOW_STATS=$L/stats-engine.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-engine.log 2>&1
for f in default compare engine; do tail -1 $L/suite-$f.log > $L/last-$f.txt; grep -E "^(FAILED|ERROR)" $L/suite-$f.log | sed "s/ - .*//" | sort > $L/failed-$f.txt; done
ls $L/mismatch-*.jsonl > $L/mismatch-files.txt 2>&1; for f in $L/mismatch-*.jsonl; do [ -f $f ] && echo "$f: $(wc -l < $f) lines"; done >> $L/mismatch-files.txt
$V/bin/python kernel/tools/script_sweep.py $L/script-sweep.jsonl --jobs 8 > $L/script-sweep.log 2>&1
$V/bin/python bench/kernel-2026-12/m5_bench.py $L/bench.jsonl --runs 3 --ks 9 > $L/bench.log 2>&1
date > $L/done
