#!/bin/zsh
# Plan item 37, the reviewer's recheck on a fresh archive of afd093d (Mac Mini).
C=/tmp/p37-fable; cd $C
I=$HOME/Work/Uni/fellowship-mod-kernel; V=$I/.venv; L=$C/logs
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE ACDC_AUDIT_MEMORY_MB ACDC_AUDIT_MAX_NODES ACDC_AUDIT_TIMEOUT
cp $I/wrap/fellowship/fsp wrap/fellowship/fsp
export ACDC_FSP=$C/wrap/fellowship/fsp
ln -sfn $V .venv
git init -q . && git add -A . > /dev/null 2>&1 && git -c user.name=review -c user.email=review@localhost commit -qm archive > /dev/null 2>&1
build() {  # $1: the kernel folder, $2: where the module goes
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $2/wheel 2>&1 | tail -3 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
wrongcopy() { rm -rf $1 && mkdir -p $1 && tar -cf - --exclude target kernel | tar -xf - -C $1 }
K=$C/kernel/target/release/aida-kernel
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -1
  cd kernel && cargo build --release -q 2>&1 | tail -2; cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c ) > $L/build-test.log 2>&1
build $C/kernel $C >> $L/build-test.log 2>&1
export PYTHONPATH=$C/site:$C
# 1. the reviewers' certificates, the corpus, the properties; my new certificates
( $V/bin/python kernel/tools/check_adversarial.py $K 2>&1 | tail -6; echo "adversarial: exit $?"
  $V/bin/python kernel/tools/check_corpus.py $K kernel/corpus --log $L/corpus-full.log 2>&1 | tail -8
  $V/bin/python kernel/tools/m3_properties.py $K 2>&1 | tail -3 ) > $L/kernel-check.log 2>&1
( for f in $L/new/*.cert; do $K check $f 2>&1 | tail -1; done ) > $L/new-certificates.log 2>&1
# 2. the decided rules through a session; the audit on decided differences
$V/bin/python $L/session.py > $L/session.log 2>&1
A=kernel/tests/adversarial/terms
$V/bin/python $L/audit_decided.py $A/bound-names-literal.cert $A/rename-not-another-variant.cert $L/new/several-names-against-nested.cert \
   $A/underscore-declared.cert $L/new/axiom-declared-twice.cert $L/new/sort-is-a-constant.cert $L/new/quantifier-over-bool-declared.cert $L/new/swap-arguments.cert > $L/audit-decided.log 2>&1
# 3. the headline benchmark, before anything heavy runs beside it
$V/bin/python bench/kernel-2026-12/m5_bench.py $L/bench.jsonl --runs 3 --ks 9 > $L/bench.log 2>&1
# 4. the three wrong kernels of G6 (the third on the new leaf rule), each against its control
$V/bin/python - <<'PY'
p = "kernel/reviews/G6-evidence/mutants/build.py"
s = open(p).read(); old = "Some(p) if p == a => Ok(()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "Some(p) if self.lift(alpha_eq(self.st, p, a))? => Ok(()),"))
PY
T=$L/three; mkdir -p $T; D=kernel/reviews/G6-evidence/mutants
( unset PYTHONPATH; $V/bin/python $D/build.py $T/modules > $T/build.log 2>&1; echo "build: exit $?" )> $L/three.out 2>&1
for case_name in fresh delta equal; do for b in baseline mutant; do
  P=$C/site:$C; [ $b = mutant ] && P=$T/modules/$case_name/site:$C
  env PYTHONPATH=$P ACDC_AUDIT=off ACDC_AUDIT_ISSUES=off ACDC_AUDIT_RATE_KERNEL=1 ACDC_AUDIT_IDLE=1 ACDC_BACKEND=fellowship \
      ACDC_SHADOW_LOG=$T/$case_name-$b-mismatch.jsonl ACDC_AUDIT_DIR=$T/$case_name-$b \
      $V/bin/python $D/check.py $case_name $b > $T/$case_name-$b.log 2>&1
  echo "$case_name $b: exit $?; $(grep -E 'kernel:|shadow mismatches|AssertionError|alarm' $T/$case_name-$b.log | cut -c1-200 | tr '\n' ';')" >> $L/three.out
done; done
# 5. the wrong engine of G5: a named axiom or moxia closes its goal whatever the name states
wrongcopy /tmp/p37-engine
$V/bin/python - <<'PY'
p = "/tmp/p37-engine/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if same(p)? => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
PY
build /tmp/p37-engine/kernel /tmp/p37-engine > $L/engine-build.log 2>&1
PYTHONPATH=/tmp/p37-engine/site:$C $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/engine-wrong-step.log 2>&1
(PYTHONPATH=/tmp/p37-engine/site:$C $V/bin/python kernel/tools/random_steps.py --seeds 31000:31300 --out $L/engine-random.jsonl 2>&1 | tail -1) > $L/engine-random.log
($V/bin/python kernel/tools/random_steps.py --seeds 31000:31400 --out $L/random-right.jsonl 2>&1 | tail -1) > $L/random-right.log
date > $L/done1
# 6. the suite: defaults; the full comparison
$V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-default.log 2>&1
env ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-compare.jsonl ACDC_SHADOW_STATS=$L/stats-compare.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-compare.log 2>&1
# the wrong engine under the full comparison
env PYTHONPATH=/tmp/p37-engine/site:$C ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-engine.jsonl ACDC_SHADOW_STATS=$L/stats-engine.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-engine.log 2>&1
for f in default compare engine; do tail -1 $L/suite-$f.log > $L/last-$f.txt; grep -E "^(FAILED|ERROR)" $L/suite-$f.log | sed "s/ - .*//" | sort > $L/failed-$f.txt; done
# 7. all scripts on both routes
$V/bin/python kernel/tools/script_sweep.py $L/script-sweep.jsonl --jobs 8 > $L/script-sweep.log 2>&1
date > $L/done2
# 8. the mutation run of the checker, and the hand-made wrong checkers of plan item 32
( cd kernel && cargo mutants -p aida-kernel -j 4 --timeout 60 --output $L/mutation 2>&1 | tail -8 ) > $L/mutants.log 2>&1
( cd kernel && $V/bin/python reviews/G4-conditions/hand32.py ) > $L/hand32.log 2>&1
date > $L/done
