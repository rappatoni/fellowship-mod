"""The OCaml source lines that the corpus scripts cite for each refusal
(kernel/corpus-src/, ``(* expect: refused @FILE:LINE | TEXT *)``; they make
the census table of kernel/SPEC.org, Part D) are where that message is
raised.  run_corpus_src.py checks the message Fellowship gives; this checks
the citation, which nothing else does."""
import re
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "kernel" / "tools"))
from trace_to_cert import code_of  # noqa: E402

SOURCES = {f: (ROOT / "wrap" / "fellowship" / f).read_text().splitlines()
           for f in ("tactics.ml", "instructions.ml", "core.ml", "main.ml")}
#: Messages built in core.ml (sorts, referents) and raised where a tactic or
#: an instruction forwards them; a name clash found by check_variable is
#: returned and raised where the step forwards it.
FORWARDED = {"type_msg m": {"Undefined", "Not_a_fun", "Not_a_pred", "Prop_kind", "Prop_not_sort", "Fun_apply_err",
                            "Pred_apply_err", "Referent_sort", "Referent_conflict", "Referent_unlisted",
                            "Referent_kind"},
             "tactic_msg m": {"Name_clash"}}
CONSTRUCTOR = {"Goal_exists_false": "Goal_exists false"}
CITATION = re.compile(r"refused @(\w+\.ml):(\d+) \| (.*?) \*\)")


def citations():
    for script in sorted((ROOT / "kernel" / "corpus-src").rglob("*.fsp")):
        for n, line in enumerate(script.read_text().splitlines(), 1):
            m = CITATION.search(line)
            if m:
                yield f"{script.relative_to(ROOT / 'kernel' / 'corpus-src')}:{n}", m.group(1), int(m.group(2)), m.group(3)


CASES = list(citations())


def test_there_are_citations():
    assert len(CASES) > 100


@pytest.mark.parametrize("where,file,line,text", CASES, ids=[c[0] for c in CASES])
def test_the_cited_line_raises_the_message(where, file, line, text):
    if file == "main.ml":                        # the parse errors: printed, not raised
        assert "Parse error" in "\n".join(SOURCES[file][line - 3:line + 1]) or \
            "set_external_error" in "\n".join(SOURCES[file][line - 8:line + 1])
        return
    code = code_of(text)
    assert code != "Unknown", f"{where}: no code for {text!r}"
    cited = " ".join(SOURCES[file][line - 1:line + 1])          # a statement may go on to the next line
    forwarded = any(pattern in cited and code in codes for pattern, codes in FORWARDED.items())
    assert CONSTRUCTOR.get(code, code) in cited or forwarded, f"{where}: {file}:{line} does not raise {code}"
    argument = re.search(r"You need to specify (.*)", text)
    if code == "Need_args" and argument:
        assert argument.group(1).rstrip(". ").replace('"', '\\"') in cited, f"{where}: other Need_args"
