"""The background audit (wrap/audit/; tasks.org aida-audit-architecture) and
the solvers' cross-check on it (aida-labeller-cross-audit).

The suite runs with the audit off and in an empty directory (conftest.py);
each test here switches it on in a directory of its own.  No test opens a
real issue: the issue hook is tested against a stub ``gh``.
"""

import json
import logging
import os
import subprocess
import sys
import time
import warnings
from pathlib import Path

import pytest

import wrap.audit as audit
from wrap.audit import alarms, checks, issues, labeller, worker
from wrap.audit.checks import Outcome


@pytest.fixture
def on(tmp_path, monkeypatch):
    """The audit on, in tmp_path, every result selected, no issues."""
    monkeypatch.setenv("ACDC_AUDIT", "on")
    monkeypatch.setenv("ACDC_AUDIT_DIR", str(tmp_path))
    monkeypatch.setenv("ACDC_AUDIT_ISSUES", "off")
    monkeypatch.setattr(alarms, "_told", set())
    monkeypatch.setattr(alarms, "_last", 0.0)
    monkeypatch.setattr(audit, "start_worker", lambda root=None: None)   # inline unless a test wants one
    return tmp_path


def _register(monkeypatch, kind, check, rate=1):
    monkeypatch.setitem(checks._CHECKS, kind, check)
    monkeypatch.setitem(checks._RATES, kind, rate)


# -- selection and the queue ---------------------------------------------------

def test_selection_is_reproducible_and_follows_the_rate(on, monkeypatch):
    _register(monkeypatch, "k", lambda p, t: Outcome("agree", ""), rate=4)
    keys = [f"key{i}" for i in range(400)]
    chosen = [k for k in keys if audit.selected("k", k)]
    assert chosen == [k for k in keys if audit.selected("k", k)]        # the same every time
    assert 60 < len(chosen) < 140                                        # about 1 in 4
    monkeypatch.setenv("ACDC_AUDIT_RATE_K", "1")
    assert all(audit.selected("k", k) for k in keys)
    monkeypatch.setenv("ACDC_AUDIT_RATE_K", "0")
    assert not any(audit.selected("k", k) for k in keys)


def test_off_means_nothing_is_queued(on, monkeypatch):
    _register(monkeypatch, "k", lambda p, t: Outcome("agree", ""))
    monkeypatch.setenv("ACDC_AUDIT", "off")
    assert audit.submit("k", {}, "x") is None
    assert not (on / "queue").exists() or not list((on / "queue").iterdir())


def test_a_key_is_audited_at_most_once(on, monkeypatch):
    _register(monkeypatch, "k", lambda p, t: Outcome("agree", "fine"))
    first = audit.submit("k", {"n": 1}, "x")
    assert first is not None and first.exists()
    assert audit.submit("k", {"n": 1}, "x") is None                     # already queued
    worker.process(on, first, 10)
    assert audit.submit("k", {"n": 1}, "x") is None                     # already seen


# -- the worker ----------------------------------------------------------------------

def test_agreement_is_logged_without_an_alarm(on, monkeypatch):
    _register(monkeypatch, "k", lambda p, t: Outcome("agree", "the same"))
    worker.process(on, audit.submit("k", {}, "x"), 10)
    (record,) = [json.loads(line) for line in (on / "audit.jsonl").read_text().splitlines()]
    assert record["verdict"] == "agree" and record["kind"] == "k"
    assert list((on / "alarms").iterdir()) == []
    assert list((on / "queue").glob("*.json")) == []


def test_a_divergence_writes_a_report_and_an_alarm(on, monkeypatch):
    _register(monkeypatch, "k", lambda p, t: Outcome(
        "diverge", "they differ", files={"a.txt": "A\n", "b.txt": "B\n"}, public_body="public"))
    name = audit.entry_id("k", "x")
    worker.process(on, audit.submit("k", {"what": 1}, "x"), 10)
    report = on / "reports" / name
    assert {p.name for p in report.iterdir()} >= {"payload.json", "a.txt", "b.txt", "REPORT.md", "public.md"}
    assert json.loads((on / "alarms" / f"{name}.alarm").read_text())["summary"] == "they differ"


def test_a_check_that_raises_is_inconclusive(on, monkeypatch):
    def broken(payload, timeout):
        raise RuntimeError("tool exploded")
    _register(monkeypatch, "k", broken)
    worker.process(on, audit.submit("k", {}, "x"), 10)
    record = json.loads((on / "audit.jsonl").read_text())
    assert record["verdict"] == "inconclusive" and "tool exploded" in record["summary"]


CHECK_MODULE = '''
import time
from wrap.audit.checks import Outcome, register
def check(payload, timeout):
    time.sleep(payload.get("sleep", 0))
    return Outcome(payload["verdict"], "fake", public_body="body")
register("fake", check, rate=1)
'''


#: The module's own start_worker, before the ``on`` fixture replaces it.
_ORIGINAL_START = audit.start_worker


@pytest.fixture
def real_worker(on, tmp_path, monkeypatch):
    """A detached worker as in production, with a fake check module."""
    mod = tmp_path / "mods"
    mod.mkdir()
    (mod / "fakecheck.py").write_text(CHECK_MODULE)
    monkeypatch.syspath_prepend(str(mod))
    monkeypatch.setenv("PYTHONPATH", os.pathsep.join(p for p in (str(mod), os.environ.get("PYTHONPATH")) if p))
    monkeypatch.setenv("ACDC_AUDIT_CHECKS", "fakecheck")
    monkeypatch.setenv("ACDC_AUDIT_IDLE", "1")
    monkeypatch.setattr(audit, "start_worker", _ORIGINAL_START)
    yield on
    for line in (on / "worker.log").read_text().splitlines() if (on / "worker.log").exists() else []:
        if line.endswith(" started"):                     # stop this test's worker, and only it
            pid = int(line.split()[-2])
            try:
                os.kill(pid, 9)
            except ProcessLookupError:
                pass


def _wait(predicate, seconds=30):
    deadline = time.time() + seconds
    while time.time() < deadline:
        if predicate():
            return True
        time.sleep(0.1)
    return False


def test_a_detached_worker_checks_the_queue_and_exits(real_worker):
    root = real_worker
    assert audit.submit("fake", {"verdict": "diverge"}, "one") is not None
    assert _wait(lambda: (root / "audit.jsonl").exists())
    assert json.loads((root / "audit.jsonl").read_text())["verdict"] == "diverge"
    assert list((root / "alarms").glob("*.alarm"))
    assert _wait(lambda: not audit.worker_running(root))                # idle, gone


def test_a_stalled_worker_never_blocks(real_worker):
    root = real_worker
    started = time.monotonic()
    audit.submit("fake", {"verdict": "agree", "sleep": 20}, "slow")
    assert _wait(lambda: audit.worker_running(root), 10)
    for i in range(5):
        audit.submit("fake", {"verdict": "agree"}, f"more{i}")
    assert time.monotonic() - started < 10                              # nothing waited for the check
    assert len(list((root / "queue").glob("*.json"))) >= 5


# -- alarms ---------------------------------------------------------------------------

def _alarm(root, name="labeller-0123456789abcdef", summary="stable: BAss gave 2, adf-bdd 1"):
    (root / "alarms").mkdir(parents=True, exist_ok=True)
    (root / "alarms" / f"{name}.alarm").write_text(json.dumps(
        {"id": name, "summary": summary, "report": str(root / "reports" / name)}))
    return name


def test_an_alarm_is_told_once_per_process(on, caplog):
    name = _alarm(on)
    with caplog.at_level(logging.WARNING, logger="wrap.audit"):
        assert alarms.check(force=True) == 1
        assert alarms.check(force=True) == 0
    (record,) = [r for r in caplog.records if r.name == "wrap.audit"]
    assert record.getMessage().startswith("audit_alarm: stable: BAss gave 2")
    assert alarms.clear(name) and alarms.open_alarms() == []


def test_an_alarm_reaches_a_service_operation_as_a_diagnostic(on, monkeypatch):
    from wrap.cli import setup_prover, execute_script
    from wrap.service import Service
    prover = setup_prover()
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            execute_script(prover, "tests/debates.fspy", strict=True, isolate=False)
        svc = Service.of(prover)
        _alarm(on)
        monkeypatch.setattr(alarms, "_last", 0.0)
        result = svc.label("tweety", "grounded")
        told = [d for d in result.diagnostics if d.logger == "wrap.audit"]
        assert len(told) == 1 and told[0].message.startswith("audit_alarm:")
        monkeypatch.setattr(alarms, "_last", 0.0)
        assert not [d for d in svc.label("tweety").diagnostics if d.logger == "wrap.audit"]
    finally:
        prover.close()


def test_the_status_command(on, monkeypatch):
    from wrap.audit.__main__ import status
    _register(monkeypatch, "k", lambda p, t: Outcome("agree", "fine"))
    worker.process(on, audit.submit("k", {}, "x"), 10)
    _alarm(on)
    text = status()
    assert "outcomes: agree 1" in text and "open alarms: 1" in text


# -- issues ---------------------------------------------------------------------------

@pytest.fixture
def stub_gh(tmp_path, monkeypatch):
    calls = tmp_path / "gh-calls.txt"
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    gh = bin_dir / "gh"
    gh.write_text(f'#!/bin/sh\necho "$@" >> {calls}\n'
                  'if [ "$2" = "create" ]; then echo https://github.com/x/y/issues/7; fi\n')
    gh.chmod(0o755)
    monkeypatch.setenv("PATH", f"{bin_dir}{os.pathsep}{os.environ['PATH']}")
    monkeypatch.setenv("ACDC_AUDIT_ISSUES", "github")
    return calls


def test_a_divergence_opens_one_issue_with_the_public_body(on, monkeypatch, stub_gh):
    _register(monkeypatch, "k", lambda p, t: Outcome("diverge", "differ", public_body="PUBLIC TEXT"))
    name = audit.entry_id("k", "x")
    worker.process(on, audit.submit("k", {}, "x"), 10)
    text = stub_gh.read_text()
    calls = [line for line in text.splitlines() if line.startswith("issue ")]
    assert calls[0].startswith("issue list --repo rappatoni/fellowship-mod --label audit-divergence")
    assert calls[1].startswith("issue create") and name in calls[1]
    assert "PUBLIC TEXT" in text
    report = on / "reports" / name
    assert (report / "issue.url").read_text().strip() == "https://github.com/x/y/issues/7"
    issues.offer(report, name, "k", Outcome("diverge", "differ", public_body="PUBLIC TEXT"))
    assert len([l for l in stub_gh.read_text().splitlines() if l.startswith("issue ")]) == 2  # not again


def test_no_issue_without_a_public_body(on, monkeypatch, stub_gh):
    _register(monkeypatch, "k", lambda p, t: Outcome("diverge", "differ"))
    worker.process(on, audit.submit("k", {}, "x"), 10)
    assert not stub_gh.exists()


def test_no_issue_unless_asked_for(on, monkeypatch, stub_gh):
    monkeypatch.setenv("ACDC_AUDIT_ISSUES", "off")
    _register(monkeypatch, "k", lambda p, t: Outcome("diverge", "differ", public_body="x"))
    worker.process(on, audit.submit("k", {}, "x"), 10)
    assert not stub_gh.exists()


# -- the solvers audit each other (aida-labeller-cross-audit) ------------------------------

@pytest.fixture
def labeller_on(on, monkeypatch):
    monkeypatch.setenv("ACDC_AUDIT_RATE_LABELLER", "1")
    from core.comp import adf_label
    monkeypatch.setattr(adf_label, "LABELLED_HOOKS", [])
    monkeypatch.setattr(labeller, "_installed", False)
    labeller.install()
    return on


def _labelled(svc_text="tweety", semantics="stable"):
    from wrap.cli import setup_prover, execute_script
    from wrap.service import Service
    prover = setup_prover()
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            execute_script(prover, "tests/debates.fspy", strict=True, isolate=False)
        Service.of(prover).label(svc_text, semantics)
    finally:
        prover.close()


@pytest.mark.parametrize("semantics", ["stable", "grounded", "complete", "preferred"])
def test_the_other_solver_agrees_at_rate_one(labeller_on, semantics):
    _labelled("tweety", semantics)
    queued = list((labeller_on / "queue").glob("labeller-*.json"))
    assert queued
    for path in queued:
        outcome = worker.process(labeller_on, path, 60)
        assert outcome.verdict == "agree", outcome.summary
    assert list((labeller_on / "alarms").iterdir()) == []


def _wrong_bass(tmp_path, complete_script):
    """A BAss that passes the self-test but answers complete wrongly."""
    stub = tmp_path / "BAss"
    stub.write_text("#!/bin/sh\n"
                    'if [ "$1" = "--stable" ]; then echo "t(s1) f(s2)"; echo "f(s1) t(s2)"; exit 0; fi\n'
                    + complete_script)
    stub.chmod(0o755)
    return str(stub)


ALL_FALSE = 'n=$(grep -c "^s(" "$2"); i=1; line=""; while [ $i -le $n ]; do line="$line f(s$i)"; i=$((i+1)); done; echo $line\n'


def test_an_injected_wrong_solver_raises_an_alarm_with_both_outputs(labeller_on, tmp_path, monkeypatch):
    _labelled("tweety", "grounded")                     # adf-bdd answers; BAss re-checks
    (path,) = list((labeller_on / "queue").glob("labeller-*.json"))
    monkeypatch.setenv("BASS_BIN", _wrong_bass(tmp_path, ALL_FALSE))
    outcome = worker.process(labeller_on, path, 60)
    assert outcome.verdict == "diverge"
    report = labeller_on / "reports" / path.stem
    assert {"models-adf-bdd.txt", "models-BAss.txt", "adf.adf", "names.json"} <= {p.name for p in report.iterdir()}
    assert "F(s1)" in (report / "models-BAss.txt").read_text()
    assert list((labeller_on / "alarms").glob("*.alarm"))
    body = (report / "public.md").read_text()
    assert "Flies" not in body and "Bird" not in body                    # no debate text in public
    assert "Flies" in (report / "names.json").read_text()                # the map stays local


def test_a_timeout_is_inconclusive(labeller_on, tmp_path, monkeypatch):
    _labelled("tweety", "grounded")
    (path,) = list((labeller_on / "queue").glob("labeller-*.json"))
    monkeypatch.setenv("BASS_BIN", _wrong_bass(tmp_path, "sleep 30\n"))
    outcome = worker.process(labeller_on, path, 1)
    assert outcome.verdict == "inconclusive" and "within" in outcome.summary


def test_a_missing_tool_is_inconclusive(labeller_on, monkeypatch):
    from core.comp import oracle
    _labelled("tweety", "grounded")
    (path,) = list((labeller_on / "queue").glob("labeller-*.json"))
    monkeypatch.setattr(oracle, "find_bass", lambda: None)
    outcome = worker.process(labeller_on, path, 60)
    assert outcome.verdict == "inconclusive" and "could not run" in outcome.summary


def test_the_hook_costs_nothing_when_the_audit_is_off(on, monkeypatch):
    monkeypatch.setenv("ACDC_AUDIT", "off")
    from core.comp import oracle
    called = []
    monkeypatch.setattr(oracle, "diamond_export", lambda adf: called.append(1) or ("", {}))
    labeller._hook(None, "stable", "BAss", [])
    assert called == []
