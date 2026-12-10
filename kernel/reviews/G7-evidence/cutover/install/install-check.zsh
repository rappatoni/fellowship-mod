#!/bin/zsh
# M9: an installation without fsp, pexpect and lark that works on the kernel alone.  Offline:
# wheels of this checkout (acdc, built with the setuptools in uv's cache; aida_kernel, built
# with maturin) into a fresh venv of the project's interpreter; run outside the checkout, with
# no fsp on PATH and ACDC_FSP unset.
cd ~/Work/Uni/fellowship-mod-kernel
R=$PWD
O=$R/bench-out/m9/install
rm -rf $O && mkdir -p $O/wheels $O/run
ST=$(dirname $(find ~/.cache/uv/archive-v0 -maxdepth 2 -type d -name setuptools | head -1))
PYTHONPATH=$ST .venv/bin/pip wheel --no-deps --no-build-isolation --no-index -w $O/wheels . > $O/wheel-acdc.log 2>&1
echo "acdc wheel: $?" > $O/steps.log
(cd kernel/crates/aida-kernel-py && PATH=$HOME/.cargo/bin:$PATH $R/.venv/bin/maturin build --release -o $O/wheels -i $R/.venv/bin/python) > $O/wheel-kernel.log 2>&1
echo "aida_kernel wheel: $?" >> $O/steps.log
$R/.python/cpython-3.12.12/bin/python3 -m venv $O/venv
$O/venv/bin/pip install --no-index $O/wheels/*.whl > $O/install.log 2>&1
echo "install: $?" >> $O/steps.log
$O/venv/bin/pip list --format=freeze > $O/pip-list.txt 2>&1
cp tests/argument_counter_render_evaluate.fspy $O/run/doc.fspy
cd $O/run
export PATH=/usr/bin:/bin ACDC_AUDIT=off ADF_BDD_BIN=$R/.venv/bin/adf-bdd BASS_BIN=$R/.venv/bin/BAss
unset ACDC_FSP FSP_PATH ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
{
  echo "which fsp: $(command -v fsp || echo none)"
  for m in pexpect lark aida_kernel wrap; do
    $O/venv/bin/python -c "import $m; print('$m', getattr($m, '__file__', ''))" 2>&1 | tail -1
  done
} > $O/environment.log
$O/venv/bin/acdc --script doc.fspy > $O/script-kernel.log 2>&1
echo "acdc --script (kernel): $?" >> $O/steps.log
cp $R/tests/rationality/cyclic_undercut.fspy debate.fspy
$O/venv/bin/acdc --script debate.fspy > $O/script-debate.log 2>&1
echo "acdc --script debate (kernel, a debate type-checked directly): $?" >> $O/steps.log
$O/venv/bin/python - > $O/service.log 2>&1 <<'PY'
from wrap.cli import setup_prover
from wrap.service import Service
s = setup_prover()
print("backend", s.backend_mode, "parser", s.parser_route, "typecheck", s.typecheck_route, type(s.backend).__name__)
report = Service.of(s).check(open("doc.fspy").read())
print("entries", len(report.entries), "ok", report.ok, "statuses", sorted({e.status for e in report.entries}))
s.close()
PY
echo "service check: $?" >> $O/steps.log
$O/venv/bin/acdc --backend fellowship --script doc.fspy > $O/script-fellowship.log 2>&1
echo "acdc --backend fellowship (expected to be refused): $?" >> $O/steps.log
echo done > $O/done
