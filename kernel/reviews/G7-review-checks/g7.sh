#!/bin/zsh
# Gate G7, the reviewer's recheck on a fresh archive of ddfb299 (Mac Mini).
cd /tmp/g7-fable
I=$HOME/Work/Uni/fellowship-mod-kernel            # the implementer's copy: its venv, interpreter and pinned fsp only
V=$I/.venv
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
cp $I/wrap/fellowship/fsp wrap/fellowship/fsp
export ACDC_FSP=/tmp/g7-fable/wrap/fellowship/fsp
L=/tmp/g7-fable/logs
git init -q . && git add -A . > /dev/null 2>&1 && git -c user.name=review -c user.email=review@localhost commit -qm archive > /dev/null 2>&1
build() {  # $1: the kernel folder, $2: where the module goes
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $2/wheel 2>&1 | tail -1 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
wrongcopy() { rm -rf $1 && mkdir -p $1 && tar -cf - --exclude target kernel | tar -xf - -C $1 }
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -1
  cd kernel && cargo build --release -q 2>&1 | tail -2; cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c
  target/release/aida-kernel check tests/adversarial/terms/*.cert > $L/adversarial.log 2>&1; echo "adversarial certificates: exit $?" ) > $L/build-test.log 2>&1
build /tmp/g7-fable/kernel /tmp/g7-fable >> $L/build-test.log 2>&1
export PYTHONPATH=/tmp/g7-fable/site:/tmp/g7-fable
# 1. the suite: no switch set, the Fellowship route, both compared
for b in default fellowship shadow; do
  if [ $b = default ]; then pre=(env); else pre=(env ACDC_BACKEND=$b); fi
  $pre ACDC_SHADOW_LOG=$L/mismatch-$b.jsonl ACDC_SHADOW_STATS=$L/stats-$b.jsonl \
    $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-$b.log 2>&1
  grep -E "^(FAILED|ERROR)" $L/suite-$b.log | sed "s/ - .*//" | sort > $L/failed-$b.txt
done
# 2. my probes on the right module
for w in defaults redeclare recording; do $V/bin/python $L/probes.py $w > $L/probe-$w.log 2>&1; done
# 3. the wrong engine of G5: a step-by-step proof, a recording, random sequences
wrongcopy /tmp/g7-engine
$V/bin/python - <<'PY'
p = "/tmp/g7-engine/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if p == g.prop => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
s = s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),")
old2 = "            Some(p) if p == g.prop => closed(leaf(Side::Left, x)),\n            Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old2) == 1
open(p, "w").write(s.replace(old2, "            Some(_) => closed(leaf(Side::Left, x)),"))
PY
build /tmp/g7-engine/kernel /tmp/g7-engine > $L/engine-build.log 2>&1
PYTHONPATH=/tmp/g7-engine/site:/tmp/g7-fable $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/engine-wrong-step.log 2>&1
PYTHONPATH=/tmp/g7-engine/site:/tmp/g7-fable $V/bin/python $L/probes.py recording > $L/engine-recording.log 2>&1
(PYTHONPATH=/tmp/g7-engine/site:/tmp/g7-fable $V/bin/python kernel/tools/random_steps.py --seeds 30000:30300 2>&1 | tail -1) > $L/engine-random.log
($V/bin/python kernel/tools/random_steps.py --seeds 30000:30400 2>&1 | tail -1) > $L/random-right.log
# 4. the three wrong kernels of G6, and a wrong engine with a wrong checker through a session
sed 's|PYTHONPATH=\$PWD$|PYTHONPATH=/tmp/g7-fable/site:$PWD|' kernel/reviews/G6-evidence/mutants/run.sh > $L/run-three.sh
ln -sfn $V .venv
( unset PYTHONPATH; sh $L/run-three.sh $L/three ) > $L/three.out 2>&1; echo "exit $?" >> $L/three.out
wrongcopy /tmp/g7-both
$V/bin/python - <<'PY'
p = "/tmp/g7-both/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if p == g.prop => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
p = "/tmp/g7-both/kernel/crates/aida-kernel/src/check.rs"
s = open(p).read()
old = "Some(p) if p == a => Ok(()),\n            Some(_) => self.fail(Error::NotTrivial),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "Some(_) => Ok(()),"))
PY
build /tmp/g7-both/kernel /tmp/g7-both > $L/both-build.log 2>&1
env PYTHONPATH=/tmp/g7-both/site:/tmp/g7-fable ACDC_AUDIT_DIR=$L/audit-wrong $V/bin/python kernel/reviews/G6-review-checks/audit_path.py wrong > $L/path-wrong.log 2>&1
env ACDC_AUDIT_DIR=$L/audit-right $V/bin/python kernel/reviews/G6-review-checks/audit_path.py right > $L/path-right.log 2>&1
# the wrong engine and checker with no switch set and the audit at its default rate: is a session's wrong theorem compared at all?
env PYTHONPATH=/tmp/g7-both/site:/tmp/g7-fable ACDC_BACKEND=shadow ACDC_SHADOW_LOG=$L/mismatch-both.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-both-shadow.log 2>&1
date > $L/done1
# 5. an installation without fsp, pexpect and lark (the packet's script, on this archive)
sed -e 's|^cd ~/Work/Uni/fellowship-mod-kernel|cd /tmp/g7-fable|' -e "s|\$R/.python/cpython-3.12.12/bin/python3|$I/.python/cpython-3.12.12/bin/python3|" \
  kernel/reviews/G7-evidence/cutover/install/install-check.zsh > $L/install-check.zsh
( unset PYTHONPATH ACDC_FSP; zsh $L/install-check.zsh ) > $L/install.out 2>&1
O=/tmp/g7-fable/bench-out/m9/install
( cd $O/run; unset PYTHONPATH ACDC_FSP; export PATH=/usr/bin:/bin ACDC_AUDIT=off ADF_BDD_BIN=$V/bin/adf-bdd BASS_BIN=$V/bin/BAss
  for f in tests/debates.fspy lib/fol.fspy tests/demo/01_arguments.fspy eval/literature3/fo_t_drinker.fspy; do
    [ -f /tmp/g7-fable/$f ] || { echo "$f: not in the archive"; continue }
    cp /tmp/g7-fable/$f extra.fspy; $O/venv/bin/acdc --script extra.fspy > extra.out 2>&1; echo "$f: exit $?, $(wc -l < extra.out) lines, $(grep -ci 'error\|traceback' extra.out) lines with error"
  done ) > $L/install-extra.log 2>&1
cp $O/steps.log $L/install-steps.log; cp $O/environment.log $L/install-environment.log; cp $O/pip-list.txt $L/install-pip-list.txt; tail -3 $O/script-fellowship.log > $L/install-fellowship-refusal.log
# 6. all scripts on both routes
$V/bin/python kernel/tools/script_sweep.py $L/script-sweep.jsonl --jobs 8 > $L/script-sweep.log 2>&1
# 7. the headline benchmark, alone on the machine
$V/bin/python bench/kernel-2026-12/m5_bench.py $L/bench.jsonl --runs 3 --ks 8,9 > $L/bench.log 2>&1
date > $L/done
