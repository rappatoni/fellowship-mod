#!/bin/zsh
# Gate G4, reviewer's runs on the Mac Mini after the first comparison of the two routes.
cd /tmp/g4-fable
V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
export ACDC_FSP=$HOME/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp PYTHONPATH=/tmp/g4-fable/site:/tmp/g4-fable
export PATH=$HOME/.cargo/bin:$PATH
while [ ! -f logs/route-mutants.done ]; do /bin/sleep 15; done
# 1. the kernel's reader of the wrapper's grammar against Lark
$V/bin/python logs/parser_fuzz.py logs/parser-short.jsonl --source short --length 4 --jobs 8 > logs/parser-short.log 2>&1
$V/bin/python logs/parser_fuzz.py logs/parser-grammar.jsonl --source grammar --seconds 480 --jobs 8 > logs/parser-grammar.log 2>&1
$V/bin/python logs/parser_fuzz.py logs/parser-chars.jsonl --source chars --seconds 180 --jobs 8 > logs/parser-chars.log 2>&1
date > logs/parser.done
# 2. the suite with the slow tests: defaults, the kernel's routes, both on shadow
for setting in "default lark replay" "kernel kernel direct" "shadow shadow shadow"; do
  set -- ${=setting}
  ( time env ACDC_PARSER=$2 ACDC_TYPECHECK_ROUTE=$3 ACDC_SHADOW_LOG=/tmp/g4-fable/logs/suite-$1-mismatches.jsonl ACDC_SHADOW_STATS=/tmp/g4-fable/logs/suite-$1-stats.jsonl \
      $V/bin/pytest -q -n 8 -m "slow or not slow" tests -p no:cacheprovider ) > logs/suite-$1.log 2>&1
done
date > logs/suites.done
# 3. wrong kernels under the shadow run and under the reviewer's changed terms
$V/bin/python logs/wrong_modules.py > logs/wrong-modules.log 2>&1
date > logs/wrong.done
# 4. G3 condition 2 again, on seeds the implementer did not use
rm -rf /tmp/g4-gen && mkdir -p /tmp/g4-gen && tar -cf - --exclude target --exclude logs --exclude site --exclude wheel . | tar -xf - -C /tmp/g4-gen
$V/bin/python kernel/tools/generator_vs_mutants.py /tmp/g4-gen --start 910000 --count 3000 --jobs 8 all > logs/generator-mutants-910000.log 2>&1
date > logs/all.done
