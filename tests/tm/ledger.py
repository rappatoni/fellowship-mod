"""The ledgers of the Tableau Machine difference tests (tasks.org,
aida-tm-difference-tests), in the pattern of tests/test_adequacy.py's KNOWN:
the tests fail when an entry is new or gone, so each phase of the round of
2026-11 that fixes a cause removes its entries here.

SELF: cases where the course and GLIF are expected not to agree, with the
statuses expected ((course, GLIF)).

DIFF: where AIDA's readings of a pronoun or indefinite differ from the
tableau's, keyed (case, ID), with (tableau readings, AIDA readings, cause).
"""

#: deliberate differences (decided by the author)
IDENTIFICATION = ("identification rule: an indefinite is identified with a candidate only where "
                  "its whole statement is argued of it (decided 2026-11-26)")
NO_MODEL = ("a pronoun with no individual: the tableau has no model at all, AIDA leaves the "
            "pronoun owed and keeps the rest")
PRESUMED = "presumed knowledge: AIDA leaves the reading undecided, the tableau takes it as certain"
CATAPHORA = ("cataphora: a pronoun may take an individual a later indefinite introduces "
             "(decided 2026-11-25); a tableau has no witness before its indefinite")
#: known bugs (aida-referents-review-findings): finding 5 (a ? choice got
#: declared constants only through the sort node) fixed 2026-11-27, Phase 3.

SELF = {
    "N-7.4.5": (("preprocessing-failed", "unsupported"), "equality: refused by the course, none in GLIF"),
    "N-7.4.10": (("preprocessing-failed", "unsupported"), "equality: refused by the course, none in GLIF"),
    "N-7.4.6-drive": (("ok", "unsupported"), "definite descriptions: the course only"),
    "N-7.4.6-dog": (("ok", "unsupported"), "definite descriptions: the course only"),
    "C-m5": (("ok", "unsupported"), "definite descriptions: the course only"),
    "C-m6": (("ok", "unsupported"), "definite descriptions: the course only"),
    "C-t2": (("ok", "unsupported"), "definite descriptions: the course only"),
    "G-test1": (("unsupported", "ok"), "0-place predicates: GLIF only"),
    "G-test2": (("unsupported", "ok"), "0-place predicates: GLIF only"),
    "C-m4": (("ok", "too-many"), "the course stops at 5 witnesses, GLIF has no limit"),
    "A-every-man-a-dog": (("ok", "too-many"), "the course stops at 5 witnesses, GLIF has no limit"),
}


def _s(*xs):
    return frozenset(xs)


DIFF = {
    ("R-plumber-knight", "b"): (_s("new", "!a"), _s("new"), IDENTIFICATION),
    ("R-knight-plumber", "b"): (_s("new", "!a"), _s("new"), IDENTIFICATION),
    ("R-he-a-man", "a"): (_s(), _s("new"), NO_MODEL),
    ("R-he-a-man", "he"): (_s(), _s("!a"), CATAPHORA),
    ("R-man-he-peter", "a"): (_s("new", "peter"), _s("new"), IDENTIFICATION),
    ("P-man-a-man-walks", "a"): (_s("new", "pedro"), _s("new"), IDENTIFICATION),
    ("P-man-walks-a-man-walks", "a"): (_s("new", "pedro"), _s("new"),
                                       IDENTIFICATION + "; written as one site"),
    ("A-every-man-a-dog", "d"): (_s("new", "peter"), _s("new"), IDENTIFICATION),
    ("K-tom-does-not-bark-presumed", "it"): (_s("fido"), _s("fido", "tom"), PRESUMED),
}
