"""Tableau Machine difference tests (tasks.org, aida-tm-difference-tests).

Run with ``make test-tm`` (marker ``tm``; left out of the default run) and
the environment variables of tmlib.py set; without them the tests skip.
The session still needs a referent-aware Fellowship and adf-bdd
(tests/conftest.py), since AIDA's side runs too.
"""

import pytest

import difference
import tmlib
from corpus import CASES
from ledger import DIFF, SELF

pytestmark = pytest.mark.tm

CFG = tmlib.config()
needs_tm = pytest.mark.skipif(CFG is None, reason="AIDA_TM_COURSE/GLIF/ELPI/ELPI_OLD not set")

_TM = {}


def tm_of(case, workdir):
    if case.id not in _TM:
        _TM[case.id] = difference.tm_side(case, CFG, workdir, timeout=20.0)
    return _TM[case.id]


@pytest.fixture(scope="module")
def workdir(tmp_path_factory):
    return tmp_path_factory.mktemp("tm")


FAST = [c for c in CASES if not c.slow]


@needs_tm
@pytest.mark.parametrize("case", FAST, ids=[c.id for c in FAST])
def test_course_and_glif_agree(case, workdir):
    """The two implementations give the same models (up to renaming
    witnesses), or differ only as SELF records."""
    tm = tm_of(case, workdir)
    statuses = (tm["course"].status, tm["glif"].status)
    if case.id in SELF:
        assert statuses == SELF[case.id][0], SELF[case.id][1]
        if statuses == ("ok", "too-many") and case.aida:
            # GLIF's first models are a prefix of an unbounded search; its
            # readings must still be among the course's
            for rid, got in tm["glif"].readings.items():
                assert got <= tm["course"].readings[rid] | {"new"}
        return
    assert statuses == ("ok", "ok")
    assert tm["course"].models == tm["glif"].models


def test_ledger_names_only_corpus_cases():
    ids = {c.id for c in CASES}
    assert {k for k, _ in DIFF} <= ids
    assert set(SELF) <= ids


AIDA = [c for c in CASES if c.aida]


@needs_tm
@pytest.mark.parametrize("case", AIDA, ids=[c.id for c in AIDA])
def test_aida_against_the_tableau(case, workdir):
    """AIDA's readings of each pronoun and indefinite equal the tableau's,
    except where DIFF records the difference and its cause."""
    tm = tm_of(case, workdir)
    got = difference.differences(case, tm, difference.aida_side(case))
    want = {rid: (t, a) for (cid, rid), (t, a, _cause) in DIFF.items() if cid == case.id}
    new = {k: v for k, v in got.items() if want.get(k) != v}
    gone = {k: v for k, v in want.items() if k not in got}
    assert not new and not gone, f"new or changed: {new}; gone: {gone}"


@needs_tm
@pytest.mark.slow
@pytest.mark.parametrize("cid", ["N-5.2.2-fido-wk", "N-7.4.2"])
def test_slow_cases(cid, workdir):
    """2026-11-25: the course finds the notes' Fido reading (in about 4
    minutes), GLIF none within the time; neither finishes the natural
    numbers."""
    case = next(c for c in CASES if c.id == cid)
    tm = difference.tm_side(case, CFG, workdir, timeout=600.0 if cid == "N-5.2.2-fido-wk" else 60.0)
    if cid == "N-5.2.2-fido-wk":
        assert tm["course"].status == "ok"
    else:
        assert tm["course"].status == "timeout" and tm["glif"].status == "timeout"
