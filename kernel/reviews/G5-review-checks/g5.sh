#!/bin/zsh
# Gate G5, the reviewer's short recheck on a fresh archive of a5c9a95 (Mac Mini).
cd /tmp/g5-fable
V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$HOME/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp
mkdir -p logs
build() {  # $1: the kernel folder, $2: where the module goes
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $2/wheel 2>&1 | tail -1 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
( cd kernel && cargo build --release -q 2>&1 | tail -2; cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c ) > logs/build-test.log 2>&1
build /tmp/g5-fable/kernel /tmp/g5-fable >> logs/build-test.log 2>&1
export PYTHONPATH=/tmp/g5-fable/site:/tmp/g5-fable
kernel/target/release/aida-kernel check kernel/tests/adversarial/terms/*.cert > logs/adversarial.log 2>&1; echo "exit $?" >> logs/adversarial.log
for b in fellowship kernel shadow; do
  env ACDC_BACKEND=$b ACDC_SHADOW_LOG=/tmp/g5-fable/logs/mismatch-$b.jsonl ACDC_SHADOW_STATS=/tmp/g5-fable/logs/stats-$b.jsonl \
    $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > logs/suite-$b.log 2>&1
  grep -E "^FAILED" logs/suite-$b.log | sed "s/ - .*//" | sort > logs/failed-$b.txt
done
# an engine with a wrong step
rm -rf /tmp/g5-wrong && mkdir -p /tmp/g5-wrong && tar -cf - --exclude target kernel | tar -xf - -C /tmp/g5-wrong
$V/bin/python - <<'PY'
p = "/tmp/g5-wrong/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = """                Some(p) if p == g.prop => closed(leaf(g.side, *x)),
                Some(_) => Err(Error::NotTrivial.into()),
            }
        }
        _ => Err(StepError::NeedArgs("at most one identifier")),"""
new = """                Some(_) => closed(leaf(g.side, *x)),
            }
        }
        _ => Err(StepError::NeedArgs("at most one identifier")),"""
assert s.count(old) == 1
s = s.replace(old, new)
old2 = """            Some(p) if p == g.prop => closed(leaf(Side::Left, x)),
            Some(_) => Err(Error::NotTrivial.into()),"""
assert s.count(old2) == 1
s = s.replace(old2, "            Some(_) => closed(leaf(Side::Left, x)),")
open(p, "w").write(s)
PY
build /tmp/g5-wrong/kernel /tmp/g5-wrong > logs/wrong-build.log 2>&1
PYTHONPATH=/tmp/g5-wrong/site:/tmp/g5-fable $V/bin/python logs/wrong_step.py > logs/wrong-step.log 2>&1
PYTHONPATH=/tmp/g5-fable/site:/tmp/g5-fable $V/bin/python logs/wrong_step.py > logs/right-step.log 2>&1
env PYTHONPATH=/tmp/g5-wrong/site:/tmp/g5-fable ACDC_BACKEND=shadow ACDC_SHADOW_LOG=/tmp/g5-fable/logs/mismatch-wrong.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > logs/suite-wrong-shadow.log 2>&1
date > logs/done
