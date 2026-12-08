"""The service layer (wrap/service.py; tasks.org, aida-service-layer): every
operation returns a result object or raises an AidaError with a stable code,
holds the session lock and collects what it logged."""

import threading
import warnings

import pytest

from core.dc.debate_graph import canonical_prop as K
from wrap.cli import setup_prover, execute_script
from wrap.service import (
    Service, Target, AidaError, NotFound, InvalidRequest, LogicRefused, ContentRefused,
    Evaluation, WitnessEvaluations, GraphResult, LabelResult, TermResult, Rendering, Shared,
    Inventory, Done, LabellerTimeout,
)


@pytest.fixture
def svc():
    p = setup_prover()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        execute_script(p, "tests/debates.fspy", strict=True, isolate=False)
    yield Service.of(p)
    p.close()


# -- targets -----------------------------------------------------------------

def test_targets(svc):
    assert svc.target("tweety") == Target("argument", "tweety")
    assert svc.target("document").kind == "document"
    assert svc.target("issue :Flies").issue == (K("Flies"), "term")
    assert svc.target("issue Flies:").issue == (K("Flies"), "context")
    with pytest.raises(InvalidRequest):
        svc.target("issue Flies")
    svc.start_debate("d", "Flies")
    assert svc.target("d").kind == "debate"


def test_one_service_per_session(svc):
    assert Service.of(svc.session) is svc


# -- queries -----------------------------------------------------------------

def test_graph_label_evaluate(svc):
    g = svc.graph("tweety", labels=True)
    assert isinstance(g, GraphResult) and {e.name for e in g.graph.edges} >= {"tweety", "penguin"}
    assert g.labels[(K("Flies"), "term")] == "IN"
    lab = svc.label("tweety", "preferred")
    assert isinstance(lab, LabelResult) and len(lab.labellings) >= 1
    ev = svc.evaluate("tweety")
    assert isinstance(ev, Evaluation) and ev.nf_class == "value" and ev.sigma[(K("Flies"), "term")] == "IN"
    assert svc.session.arguments["tweety"].labelled_nf is ev.normal_form
    allw = svc.evaluate("tweety", mode="credulous", witness="all")
    assert isinstance(allw, WitnessEvaluations) and allw.results


def test_graph_overlay_of_a_semantics_and_mode(svc):
    # The overlay is grounded unless a semantics is named, and says which it is.
    g = svc.graph("tweety", labels=True)
    assert g.labelling == "grounded labelling"
    sk = svc.graph("tweety", labels=True, semantics="preferred")
    assert sk.labelling.startswith("preferred, skeptical")
    cr = svc.graph("tweety", labels=True, semantics="preferred", mode="credulous")
    assert cr.labelling.startswith("preferred, credulous: labelling ")
    assert cr.labels[(K("Flies"), "term")] == "IN"
    with pytest.raises(InvalidRequest, match="credulous needs an issue"):
        svc.graph("document", labels=True, semantics="preferred", mode="credulous")
    with pytest.raises(InvalidRequest):
        svc.graph("tweety", labels=True, semantics="admissible")


def test_the_document_graph(svc):
    g = svc.graph("document")
    assert g.graph is svc.session.graph


def test_terms_and_renderings(svc):
    t = svc.term("tweety")
    assert isinstance(t, TermResult) and t.which == "unfolded"
    registered = svc.term("tweety", "registered")          # the argument as registered
    assert registered.which == "registered" and registered.term is svc.session.arguments["tweety"].body
    for retired in ("enriched", "normal"):
        with pytest.raises(InvalidRequest):
            svc.term("tweety", retired)
    with pytest.raises(NotFound):
        svc.term("tweety", "evaluated")                    # not evaluated yet
    svc.evaluate("tweety")
    assert svc.term("tweety", "evaluated").term is not None
    r = svc.render("tweety", "unfolded", "vanilla")
    assert isinstance(r, Rendering) and r.text
    plain = svc.render("tweety")                            # the default is the unfolded term
    assert plain.which == "unfolded" and plain.text.startswith(svc.render("tweety", "unfolded").text)
    assert isinstance(svc.unfold("issue :Flies"), TermResult)


def test_share(svc):
    sh = svc.share("tweety")
    assert isinstance(sh, Shared) and sh.display == "Flies[t]" and sh.text
    assert not hasattr(svc, "tree")                         # the tree renderer is removed


def test_inventory(svc):
    inv = svc.inventory()
    assert isinstance(inv, Inventory) and inv.logic == "lk"
    names = {a.name: a for a in inv.arguments}
    assert names["penguin"].anti and names["tweety"].in_document
    assert inv.declarations["bird"][1] == "Bird" and inv.names["tweety"] == "argument"


# -- errors ------------------------------------------------------------------

def test_not_found_and_invalid(svc):
    with pytest.raises(NotFound) as e:
        svc.evaluate("nobody")
    assert e.value.code == "not_found" and e.value.stage is None
    with pytest.raises(InvalidRequest):
        svc.evaluate("tweety", mode="sceptical")
    with pytest.raises(InvalidRequest):
        svc.evaluate("document")


def test_a_refusal_names_its_stage(svc):
    svc.new_document("lj")
    svc.command("declare P : bool.")
    svc.record_argument("p", "P", ["by default"])
    with pytest.raises(LogicRefused) as e:
        svc.graph("p")
    assert e.value.code == "logic" and e.value.stage == "graph"
    assert isinstance(e.value, AidaError)


# -- diagnostics -------------------------------------------------------------

@pytest.fixture
def naf_olon():
    """tests/naf_olon.fspy: Pfirst and Qfirst have no stable labelling (an
    odd loop), Rfirst has one."""
    p = setup_prover()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        execute_script(p, "tests/naf_olon.fspy", strict=False, stop_on_error=False, isolate=False)
    yield Service.of(p)
    p.close()


# The default semantics is stable (tasks.org, aida-default-semantics-not-preferred).

def test_evaluation_defaults_to_stable(svc):
    assert svc.evaluate("tweety").semantics == "stable"
    assert svc.evaluate("tweety", mode="credulous").semantics == "stable"
    assert svc.evaluate("tweety", mode="credulous", witness="all").semantics == "stable"
    assert svc.evaluate("tweety", semantics="preferred").semantics == "preferred"


def test_without_a_stable_labelling_the_default_falls_back_to_grounded(naf_olon):
    assert naf_olon.label("Pfirst", "stable").labellings == []
    for mode in ("skeptical", "credulous"):
        ev = naf_olon.evaluate("Pfirst", mode=mode)
        assert ev.semantics == "grounded"
        assert any("No stable labelling exists" in d.message and "grounded" in d.message
                   for d in ev.diagnostics)
    assert naf_olon.evaluate("Rfirst").semantics == "stable"


def test_an_explicit_stable_without_labellings_is_refused(naf_olon):
    with pytest.raises(AidaError, match="No labelling exists under stable"):
        naf_olon.evaluate("Pfirst", semantics="stable")


def test_a_graph_mode_alone_takes_the_default(svc, naf_olon):
    g = svc.graph("tweety", labels=True, semantics=None, mode="credulous")
    assert g.labelling.startswith("stable, credulous")
    g = naf_olon.graph("Pfirst", labels=True, semantics=None, mode="skeptical")
    assert g.labelling.startswith("grounded labelling: no stable labelling exists")
    g = naf_olon.graph("Pfirst", labels=True, semantics="stable", mode="skeptical")
    assert g.labels is None and g.labelling == "no stable labelling exists"


def test_warnings_are_collected_on_the_result(svc):
    # penguin presumes Penguin, photo refutes it on a presumption of Photo:
    # nothing opposes; build an onus conflict to get a warning.
    svc.record_argument("pengNot", "Penguin", ["by default"], anti=True)
    svc.record_argument("pengYes", "Penguin", ["by default"])
    g = svc.graph("penguin")
    assert any("Opposing presumptions" in d.message for d in g.diagnostics)


def test_warnings_are_collected_on_the_error(svc):
    svc.new_document("lj")
    svc.command("declare P : bool.")
    svc.record_argument("p", "P", ["by default"])
    with pytest.raises(LogicRefused) as e:
        svc.graph("p")
    assert any("refused in lj" in d.message for d in e.value.diagnostics)


def test_a_thread_collects_only_its_own_warnings(svc):
    import logging
    barrier = threading.Barrier(2)

    def noisy():
        barrier.wait()
        logging.getLogger("core.test").warning("from another thread")

    t = threading.Thread(target=noisy)
    t.start()
    barrier.wait()
    seen = svc.graph("tweety").diagnostics
    t.join()
    assert not any("another thread" in d.message for d in seen)


# -- content -----------------------------------------------------------------

def test_record_state_prove(svc):
    done = svc.record_argument("wing", "Flies", ["cut (Bird -> Flies) r", "by default", "next",
                                                  "elim", "axiom bird", "axiom r"])
    assert isinstance(done, Done) and "wing" in svc.session.arguments
    with pytest.raises(ContentRefused) as e:
        svc.record_argument("wing", "Flies", ["by default"])
    assert e.value.cause.__class__.__name__ == "NameClash"
    svc.state("lemma", "lb", "Bird")
    assert svc.session.names["lb"] == "statement"
    proved = svc.prove("lb", ["axiom bird"])
    assert proved.value.citable


def test_register_and_adopt(svc):
    svc.register("demo", "Bird", "μthesis:Bird.<bird:Bird||thesis:Bird>", strict=True)
    assert svc.session.arguments["demo"].citable
    with pytest.raises(NotFound):
        svc.adopt("nothing*", "x")


def test_debates(svc):
    svc.start_debate("d", "Flies", "pro", "closed")
    svc.move("tweety")
    svc.move("penguin", "rebut", "tweety")
    with pytest.raises(ContentRefused):
        svc.move("photo", "rebut", "penguin")               # a presumption, not an obligation
    svc.move("photo", "undermine", "penguin")
    done = svc.close_debate()
    assert done.value.finished and svc.evaluate("d").nf_class == "value"



def test_a_debate_is_type_checked_once_per_state(svc, monkeypatch):
    """aida-debate-typecheck-cache: evaluate, graph and term on the same
    state of a debate share one replay; a new move or a new declaration
    checks again.  An extension takes the same path in its own session."""
    import core.dc.typecheck
    replays, check = [], core.dc.typecheck.typecheck
    monkeypatch.setattr(core.dc.typecheck, "typecheck",
                        lambda *a, **k: (replays.append(a[2]), check(*a, **k))[1])
    svc.start_debate("d", "Flies", "pro", "closed")
    svc.move("tweety")
    svc.move("penguin", "rebut", "tweety")
    svc.graph("d", labels=True)                            # while it is recorded
    svc.graph("d")
    assert replays == ["d"]
    svc.move("photo", "undermine", "penguin")
    svc.close_debate()
    svc.evaluate("d")
    svc.graph("d", labels=True)
    svc.term("d")
    assert svc.evaluate("d", mode="credulous", semantics="preferred").nf_class == "value"
    assert replays == ["d", "d"]
    svc.command("declare Wings : bool.")                   # a new revision
    svc.graph("d")
    assert replays == ["d", "d", "d"]


def test_settings_and_documents(svc):
    assert svc.set_typecheck("off").message == "off" and svc.session.typecheck_enabled is False
    svc.set_typecheck("on")
    assert svc.set_pipeline("shared").message == "shared debate"
    svc.set_pipeline("unfolded")
    with pytest.raises(InvalidRequest):
        svc.set_pipeline("sideways")
    svc.new_document("lk", True)
    assert svc.inventory().logic == "minimal lk" and not svc.session.arguments
    svc.load("tests/demo/05_even_loop.fspy")
    assert "Pdefault" in svc.session.arguments


def test_operations_hold_the_session_lock(svc):
    # While another thread holds the lock, an operation waits.
    held, released, done = threading.Event(), threading.Event(), []

    def holder():
        with svc.session.lock:
            held.set()
            released.wait(5)

    t = threading.Thread(target=holder)
    t.start()
    held.wait(5)
    worker = threading.Thread(target=lambda: done.append(svc.inventory()))
    worker.start()
    worker.join(0.3)
    assert not done                                   # blocked on the lock
    released.set()
    worker.join(5)
    t.join(5)
    assert done


# -- checking a whole document (aida-document-check) --------------------------

CHECKED = open("tests/debates.fspy").read() + """debate pro closed d : Flies.
tweety.
rebut penguin tweety.
rebut photo penguin.
ct.
evaluate d.
evaluate nobody.
explain d.
argument broken : (Flies).
axiom nothing.
dixi.
"""


def test_a_document_check_reports_every_command(svc):
    import json
    import jsonschema
    from wrap.serialize import to_json
    report = svc.check(CHECKED)
    out = to_json(report, svc.session)
    jsonschema.validate(out, json.load(open("wrap/schemas/aida.schema.json")))
    assert out["kind"] == "report" and out["ok"] is False
    problems = {(e["span"]["line"], e["command"], e["status"]) for e in out["entries"]
                if e["status"] not in ("ok", "comment")}
    assert problems == {(44, "move", "refused"), (47, "evaluate", "reported"),
                        (48, "explain", "skipped"), (51, "dixi", "refused")}
    evaluation = next(e for e in out["entries"] if e["command"] == "evaluate" and e["status"] == "ok")
    assert evaluation["span"]["line"] == 46 and evaluation["result"]["verdict"] == "open"


def test_an_argument_the_graph_cannot_take_is_refused_on_its_own_entry(svc, monkeypatch):
    """An argument Fellowship accepts but the document graph cannot take is
    refused at its `dixi` and not registered (tasks.org,
    aida-refuse-dropped-argument; it used to be registered with a warning,
    aida-check-dropped-argument).  The presumed open formula that used to
    be dropped is a presumption in its context since 2026-10-20, so the
    refusal is forced here."""
    import wrap.prover
    from core.dc.debate_graph import DebateCompileError

    def refuse(body, name, **kw):
        raise DebateCompileError(f"Edge '{name}': refused for the test.")

    monkeypatch.setattr(wrap.prover, "compile_debate", refuse)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        report = svc.check("lk.\ndeclare A : bool.\nargument a : (A -> A).\nelim h.\naxiom h.\ndixi.\n")
    dixi = [e for e in report.entries if e.kind == "dixi"]
    assert len(dixi) == 1 and dixi[0].status == "refused"
    assert "cannot be added to the document graph" in dixi[0].message
    assert "a" not in svc.session.arguments
    assert "a" not in svc.session.names


def test_an_argument_over_a_conjunction_is_refused_in_one_line(svc):
    """tasks.org, aida-unsupported-connective-crash: `dixi` on an argument
    whose conclusion or tactics mention /\\ or \\/ is refused, and the check
    goes on to the next entry."""
    from pathlib import Path
    text = (Path(__file__).parent / "connectives_refused.fspy").read_text()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        report = svc.check(text)
    dixi = [e for e in report.entries if e.kind == "dixi"]
    assert [e.status for e in dixi] == ["refused"] * 3
    assert "conjunction (/\\)" in dixi[0].message and "disjunction (\\/)" in dixi[2].message
    assert all("\n" not in e.message for e in dixi)
    assert not report.ok
    assert svc.check("lk.\ndeclare A : bool.\nargument a : (A).\nby default.\ndixi.\n").ok


def test_a_check_starts_a_new_document_each_time(svc):
    first = svc.check("lk.\ndeclare A : bool.\n")
    second = svc.check("lk.\ndeclare A : bool.\n")
    assert first.ok and second.ok                        # no "already declared"


def test_a_check_stops_at_stop(svc):
    report = svc.check("lk.\n%stop\ndeclare A : bool.\n")
    assert [o.status for o in report.entries] == ["ok", "stop"]


# -- the transport (aida-transport-limits) -------------------------------------

def test_long_commands_reach_fellowship(svc):
    s = svc.session
    names = ",".join(f"X{i}" for i in range(400))
    svc.command(f"declare {names} : bool.")
    assert "X399" in s.declarations
    prop = " -> ".join(f"X{i}" for i in range(300)) + " -> X0"
    assert len(prop) > 2000
    state = s.send_command(f"theorem long : ({prop}).", include_ui=True)   # Fellowship itself
    assert "goal" in str(state.get("goals")) or state.get("goals")
    s.send_command("discard theorem.")


@pytest.mark.fellowship   # tests Fellowship itself: runs on its backend (tests/conftest.py)
def test_a_command_reaches_fellowship_in_one_write(monkeypatch):
    """Fellowship prompts for each newline it reads, so a newline written
    apart from its command can put that prompt into the reply."""
    s = setup_prover()
    written, send = [], s.prover.send
    monkeypatch.setattr(s.prover, "send", lambda text: (written.append(text), send(text))[1])
    s.send_command("lk.")
    s.close()
    assert written == ["lk.\n", "quit.\n"]


@pytest.mark.fellowship   # tests Fellowship itself: runs on its backend (tests/conftest.py)
def test_closing_a_prover_whose_fellowship_has_gone():
    s = setup_prover()
    s.prover.proc.kill()
    s.prover.proc.wait()
    s.close()


def test_a_labeller_timeout_is_a_service_error(svc, monkeypatch):
    # aida-labeller-timeout-error: no subprocess.TimeoutExpired reaches a caller
    import subprocess
    from core.comp import oracle
    monkeypatch.setattr(oracle, "subprocess", subprocess)   # not the suite's remembered answers
    monkeypatch.setenv("ADF_BDD_TIMEOUT", "0.000001")
    with pytest.raises(LabellerTimeout, match="ADF_BDD_TIMEOUT") as e:
        svc.label("tweety", "preferred")
    assert e.value.code == "adf_bdd_timeout" and e.value.stage == "label"
    with pytest.raises(LabellerTimeout):
        svc.evaluate("tweety", mode="credulous", semantics="preferred")
    g = svc.graph("tweety", labels=True, semantics="preferred")
    assert g.labels is None and "ADF_BDD_TIMEOUT" in g.labels_unavailable


# -- importing (aida-scasp-importer-provenance) -----------------------------------

class _StubImport:
    def to_fspy_with_sources(self, *, name="imported"):
        text = 'lk.\ndeclare A:bool.\ndeclare a:(A).\nregister ' + name + ' : A := "μalpha1:A.<a||alpha1>".\n'
        return text, {"blocks": [{"span": {"line": 4, "col": 1, "end_line": 4, "end_col": 52},
                                  "kind": "argument", "name": name,
                                  "source": {"pointer": "/answers/0/tree/0", "atom": "a"}}],
                      "binders": {"alpha1": {"pointer": "/answers/0/tree/0", "atom": "a"}}}

    def to_fspy(self, *, name="imported"):
        return self.to_fspy_with_sources(name=name)[0]


def test_an_import_is_checked_with_its_provenance(svc, monkeypatch):
    import json
    import jsonschema
    from wrap import importers
    from wrap.serialize import to_json
    monkeypatch.setattr(importers, "load_importer",
                        lambda language: (lambda data: _StubImport()) if language == "stub"
                        else (_ for _ in ()).throw(importers.ImporterNotFound(language)))
    report = svc.import_document("stub", {"answers": []}, name="from_stub")
    out = to_json(report, svc.session)
    jsonschema.validate(out, json.load(open("wrap/schemas/aida.schema.json")))
    assert out["kind"] == "import" and out["ok"] is True
    assert "from_stub" in svc.session.arguments
    assert out["sources"]["binders"]["alpha1"]["atom"] == "a"
    with pytest.raises(NotFound):
        svc.import_document("klingon", {})


def test_a_failed_block_leaves_fellowship_clean(svc):
    # the refused replay closes the theorem it opened, so the next command -
    # here the type check of an evaluation - is not refused for an open proof
    report = svc.check(open("tests/debates.fspy").read()
                       + "argument broken : (Flies).\naxiom nothing.\ndixi.\n")
    assert [(o.kind, o.status) for o in report.entries if o.status not in ("ok", "comment")] == \
        [("dixi", "refused")]
    assert svc.evaluate("tweety").nf_class == "value"
