"""The kernel's certificates in the background audit (wrap/audit/kernel.py; kernel/PLAN.md §7,
plan items 26 and 33; M8).  The checks run the pinned Fellowship, and Rocq and Vampire where they
are installed (a missing tool makes its part inconclusive).  AI-written (Claude Opus 5.5)."""

import json
import os
import time
from pathlib import Path

import pytest

aida_kernel = pytest.importorskip("aida_kernel")

from wrap import audit
from wrap.audit import alarms
from wrap.audit import kernel as ak

TIMEOUT = 300


def cert(lines, verdict="accepted strict"):
    return "aida-certificate 1\nid test\n" + "\n".join(lines) + f"\nverdict {verdict}\n"


#: A proof of A -> A, accepted by the kernel and by Fellowship.
GOOD = cert(["logic lk full", "declare A : bool.", "statement theorem good : (A -> A).", "side proof",
             "term-origin caller", "term \\x:A.x"])

#: D-01: the kernel reads ~Zorblax as Zorblax -> false, Fellowship does not, so the kernel accepts a
#: closed term Fellowship refuses.  The names stand for statement text that must stay private.
FELLOWSHIP_REFUSES = cert(["logic lk full", "declare Zorblax : bool.", "declare qwerty : (~Zorblax).",
                           "statement theorem florp : (Zorblax -> false).", "side proof", "term-origin caller",
                           "term qwerty"])

#: D-15: a first-order binder named _ : the kernel refuses, Fellowship accepts.
KERNEL_REFUSES = cert(["logic lk full", "declare N : type.", "declare A : bool.",
                       "statement theorem under : (forall x:N, A -> A).", "side proof", "term-origin caller",
                       "term \\_:N.\\h:A.h"], verdict="refused Affine_first_order_binder at 1")


@pytest.fixture
def on(tmp_path, monkeypatch):
    """The audit on in tmp_path, every kernel result selected, no worker, no issues."""
    monkeypatch.setenv("ACDC_AUDIT", "on")
    monkeypatch.setenv("ACDC_AUDIT_DIR", str(tmp_path))
    monkeypatch.setenv("ACDC_AUDIT_ISSUES", "off")
    monkeypatch.setenv("ACDC_AUDIT_RATE_KERNEL", "1")
    monkeypatch.setenv("ACDC_AUDIT_RATE_KERNEL_REFUSED", "1")
    monkeypatch.setattr(alarms, "_told", set())
    monkeypatch.setattr(audit, "start_worker", lambda root=None: None)
    return tmp_path


# -- the rules ---------------------------------------------------------------------------------

@pytest.mark.parametrize("lines, reason", [
    (["declare _ : bool."], "D-06"),
    (["declare N : type.", "declare c : N.", "declare z : c."], "D-05"),
    (["declare N : type.", "declare A : bool.", "declare ax : (A).", "term \\ax:N.ax"], "D-17"),
    (["declare N : type.", "declare ax : N.", "declare ax : (true)."], "D-17"),
])
def test_what_rocq_does_not_check_is_decided_from_the_certificate(lines, reason):
    assert reason in (ak.rocq_unsupported(cert(lines)) or "")


def test_an_ordinary_certificate_goes_to_rocq():
    assert ak.rocq_unsupported(cert(["declare A, B : bool.", "statement theorem t : (A - B)."])) is None
    assert ak.rocq_unsupported(GOOD) is None
    assert ak.rocq_unsupported(cert(["declare N : type.", "declare c : N.", "declare P : N -> bool.",
                                     "declare h : (P[c]).", "term ;:h:P c.<h:P c:h>"])) is None
    assert ak.rocq_unsupported(cert(["declare N : type.", "declare P : N -> bool.",
                                     "statement theorem t : (forall x:N, P[x] -> P[x]).",
                                     "term \\x:N.\\h:P x.h"])) is None


def test_vampire_is_restricted_to_the_axioms_the_term_names():
    problem = "tff(p_A_type, type, p_A: $o).\ntff(ax_used, axiom, p_A).\ntff(ax_other, axiom, ~p_A).\n" \
              "tff(conj, conjecture, p_A).\n"
    closed = "statement theorem t : (A).\nterm used\n"
    kept = ak.restrict_to_term(problem, closed)
    assert "ax_used" in kept and "ax_other" not in kept and "conjecture" in kept and "p_A_type" in kept


# -- the checks ----------------------------------------------------------------------------------

def test_an_accepted_certificate_is_confirmed_by_fellowship():
    outcome = ak.check_accepted({"certificate": GOOD}, TIMEOUT)
    parts = outcome.details["parts"]
    assert parts["original"] == "accepted", outcome.files.get("original-replay.out")
    assert parts["closing"] == "ok" and parts["fellowship"] == "confirmed", outcome.summary
    assert outcome.verdict in ("agree", "inconclusive")
    assert parts["rocq"] in ("confirmed", "rocq missing")
    assert parts["vampire"].startswith(("confirmed", "vampire missing"))


@pytest.mark.fellowship
@pytest.mark.parametrize("identifier", ["ad399f6d1c8d13c7", "67543f7416322a89", "c3656e5c1ce3a6b5"])
def test_original_replay_including_open_proof_refutation_and_denial(identifier, tmp_path):
    certificate = (Path(ak._ROOT) / "kernel/corpus/certs" / (identifier + ".cert")).read_text()
    parts, files, diverging, incomplete = {}, {}, [], []
    ak.original_replay(certificate, tmp_path, TIMEOUT, parts, files, diverging, incomplete, True)
    assert parts == {"original": "accepted"} and not diverging and not incomplete, files


def test_environment_statement_without_outer_parentheses(tmp_path):
    certificate = GOOD.replace("(A -> A)", "(A) -> (A)")
    parts, files, diverging, incomplete = {}, {}, [], []
    ak.original_replay(certificate, tmp_path, TIMEOUT, parts, files, diverging, incomplete, True)
    assert parts["original"] == "accepted", files


#: The reviewer's two theorems of plan item 37 (kernel/reviews/P37-review.md, finding 1): right by
#: the author's decisions, refused by Fellowship as the kernel wrote them.
PRE = ["logic lk full", "declare N : type.", "declare P : N -> bool.", "declare R : N -> N -> bool."]
RENAMED = cert(PRE + ["declare ax : (forall x:N, P[x]).", "statement theorem t : (forall y:N, P[y]).",
                      "side proof", "term-origin caller", "term ax"])
NESTED = cert(PRE + ["declare ax : (forall a,x:N,R[a][x]).", "statement theorem t : (forall x,x2:N,R[x][x2]).",
                     "side proof", "term-origin caller",
                     "term \\x:N.;:k:forall x2:N,R x x2.<ax:forall a,x:N,R a x:x*k>"])


@pytest.mark.parametrize("certificate", [RENAMED, NESTED], ids=["D-01", "D-02"])
def test_a_decided_difference_raises_no_alarm(certificate):
    """P37 condition 2: what goes to Fellowship has one quantifier per name and literal leaves."""
    outcome = ak.check_accepted({"certificate": certificate}, TIMEOUT)
    parts = outcome.details["parts"]
    assert outcome.verdict != "diverge", outcome.summary
    assert parts["original"] == "accepted" and parts["fellowship"] == "confirmed", outcome.summary
    assert parts["rocq"] in ("confirmed", "rocq missing")
    assert "forall a,x" not in outcome.files["for-fellowship.cert"]


def test_a_difference_below_a_conjunction_is_not_checked_by_fellowship():
    certificate = cert(PRE + ["declare A : bool.", "declare ax : (A /\\ forall x:N, P[x]).",
                              "statement theorem t : (A /\\ forall y:N, P[y]).", "side proof",
                              "term-origin caller", "term ax"])
    outcome = ak.check_accepted({"certificate": certificate}, TIMEOUT)
    parts = outcome.details["parts"]
    assert outcome.verdict == "inconclusive", outcome.summary
    assert parts["original"].startswith("not checked by Fellowship: bound names (D-01)")
    assert parts["fellowship"] == parts["original"] and parts["closing"] == "ok"
    assert parts["vampire"].startswith(("confirmed", "vampire missing"))


def test_a_closed_term_fellowship_refuses_diverges():
    outcome = ak.check_accepted({"certificate": FELLOWSHIP_REFUSES}, TIMEOUT)
    assert outcome.verdict == "diverge" and "Fellowship refuses the closed term" in outcome.summary
    assert "closed.cert" in outcome.files and "fellowship.out" in outcome.files


def test_a_term_the_kernel_refused_and_fellowship_accepts_diverges():
    outcome = ak.check_refused({"certificate": KERNEL_REFUSES}, TIMEOUT)
    assert outcome.verdict == "diverge", outcome.summary
    assert outcome.details["parts"]["fellowship"] == "accepts the term"


def test_a_term_both_refuse_agrees():
    wrong = cert(["logic lk full", "declare A, B : bool.", "statement theorem t : (A -> B).", "side proof",
                  "term-origin caller", "term \\x:A.x"], verdict="refused Not_trivial at 1")
    outcome = ak.check_refused({"certificate": wrong}, TIMEOUT)
    assert outcome.verdict == "agree" and outcome.details["parts"]["fellowship"] == "refuses the term"


def test_the_public_body_carries_no_statement_text():
    outcome = ak.check_accepted({"certificate": FELLOWSHIP_REFUSES}, TIMEOUT)
    body = outcome.public_body
    assert body and "kind: kernel" in body and "certificate sha256:" in body
    for private in ("Zorblax", "qwerty", "florp", "->", "~"):
        assert private not in body, private
    assert "Zorblax" in outcome.files["certificate.cert"]            # it stays in the local report


def test_a_missing_tool_is_inconclusive_not_fatal(monkeypatch, tmp_path):
    monkeypatch.setattr(ak, "reference_fsp", lambda: (None, "not built"))
    monkeypatch.setenv("PATH", str(tmp_path))                     # no rocq, no vampire
    outcome = ak.check_accepted({"certificate": GOOD}, TIMEOUT)
    parts = outcome.details["parts"]
    assert outcome.verdict == "inconclusive"
    assert parts["fellowship"] == "not run" and parts["vampire"] == "vampire missing"


def test_the_term_size_is_its_nodes():
    assert aida_kernel.term_size(GOOD) == 2
    assert aida_kernel.term_size(FELLOWSHIP_REFUSES) == 1


def test_a_term_past_the_size_bound_is_not_taken_on_by_fellowship(monkeypatch):
    """G7 condition 2: past ACDC_AUDIT_MAX_NODES the Fellowship check (and so Rocq) is not run;
    inconclusive, never an alarm, even for a term Fellowship would refuse."""
    monkeypatch.setenv("ACDC_AUDIT_MAX_NODES", "1")
    outcome = ak.check_accepted({"certificate": GOOD}, TIMEOUT)
    parts = outcome.details["parts"]
    assert outcome.verdict == "inconclusive" and "too large: 2 nodes" in outcome.summary
    assert parts["original"].startswith("not checked: too large") and parts["fellowship"].startswith("not checked")
    assert parts["rocq"].startswith("not run") and parts["closing"] == "ok"
    monkeypatch.setenv("ACDC_AUDIT_MAX_NODES", "0")
    assert ak.check_accepted({"certificate": FELLOWSHIP_REFUSES}, TIMEOUT).verdict != "diverge"
    refused = ak.check_refused({"certificate": KERNEL_REFUSES}, TIMEOUT)
    assert refused.verdict == "inconclusive" and refused.details["parts"]["fellowship"].startswith("not checked")


def test_the_size_bound_is_30000_nodes_by_default(monkeypatch):
    monkeypatch.delenv("ACDC_AUDIT_MAX_NODES", raising=False)
    assert ak.MAX_NODES == 30_000 and ak.too_large(GOOD) is None


# -- submission ------------------------------------------------------------------------------------

def test_a_certificate_is_queued_under_its_verdicts_kind(on):
    assert ak.submit_certificate(GOOD, "test") is not None
    assert ak.submit_certificate(KERNEL_REFUSES, "test") is not None
    kinds = sorted(json.loads(p.read_text())["kind"] for p in (on / "queue").glob("*.json"))
    assert kinds == ["kernel", "kernel_refused"]


def test_env_check_and_registration_submit_the_actual_verdict(on):
    env = aida_kernel.Kernel().env("lk", False).command("declare A, B : bool.")
    statement = "theorem t : (A -> B)."
    assert env.check(statement, r"\x:A.?1")[0] == "accepted"
    with pytest.raises(aida_kernel.KernelError):
        env.add_theorem(statement, r"\x:A.?1")
    env.add_theorem("theorem id : (A -> A).", r"\x:A.x")
    entries = [json.loads(p.read_text()) for p in (on / "queue").glob("*.json")]
    assert sorted((e["payload"]["source"], e["kind"]) for e in entries) == [
        ("env.add_theorem", "kernel"), ("env.add_theorem", "kernel_refused"), ("env.check", "kernel")]
    open_cert = next(e["payload"]["certificate"] for e in entries if e["payload"]["source"] == "env.check")
    assert "site 1 obligation right" in open_cert
    refused = next(e["payload"] for e in entries if e["kind"] == "kernel_refused")
    assert ak.check_refused(refused, TIMEOUT).verdict == "agree"


def test_the_engines_qed_submits_its_certificate(on, monkeypatch):
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    from wrap.cli import setup_prover
    p = setup_prover()
    try:
        for c in ["declare A, B : bool.", "theorem t : (A -> A).", "elim x.", "axiom x.", "qed."]:
            p.send_command(c)
    finally:
        p.close()
    queued = [json.loads(q.read_text()) for q in (on / "queue").glob("*.json")]
    assert len(queued) == 1 and queued[0]["kind"] == "kernel"
    certificate = queued[0]["payload"]["certificate"]
    assert "statement theorem t : (A->A)." in certificate and "verdict accepted strict" in certificate


def test_nothing_is_printed_when_the_audit_is_off(monkeypatch):
    monkeypatch.setenv("ACDC_AUDIT", "off")

    class Session:
        def certificate(self):
            raise AssertionError("printed although the audit is off")
    ak.submit_from_engine(Session())


# -- end to end ------------------------------------------------------------------------------------

def test_end_to_end_at_rate_one(tmp_path, monkeypatch):
    """A proof through the kernel backend, the audit on at rate 1, a real detached worker: the
    certificate is checked and the outcome logged, with Fellowship's confirmation."""
    monkeypatch.setenv("ACDC_AUDIT", "on")
    monkeypatch.setenv("ACDC_AUDIT_DIR", str(tmp_path))
    monkeypatch.setenv("ACDC_AUDIT_ISSUES", "off")
    monkeypatch.setenv("ACDC_AUDIT_RATE_KERNEL", "1")
    monkeypatch.setenv("ACDC_AUDIT_IDLE", "2")
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    from wrap.cli import setup_prover
    p = setup_prover()
    try:
        for c in ["declare N : type.", "declare P : N -> bool.",
                  "theorem e2e : (forall x:N, P[x] -> P[x]).", "elim x.", "elim h.", "axiom h.", "qed."]:
            p.send_command(c)
    finally:
        p.close()
    log = tmp_path / "audit.jsonl"
    deadline = time.time() + TIMEOUT
    while time.time() < deadline and not log.exists():
        time.sleep(0.2)
    assert log.exists(), "the worker logged nothing"
    record = json.loads(log.read_text().splitlines()[0])
    assert record["kind"] == "kernel" and record["verdict"] in ("agree", "inconclusive"), record
    assert record["details"]["parts"]["fellowship"] == "confirmed"
    assert not list((tmp_path / "alarms").glob("*.alarm"))
    deadline = time.time() + 30
    while time.time() < deadline and audit.worker_running(tmp_path):
        time.sleep(0.2)
    assert not audit.worker_running(tmp_path)
    assert os.listdir(tmp_path / "queue") == []
