"""Migrate .fspy scripts to negation as a derived connective (tasks.org,
aida-derived-negation).

Fellowship no longer sees ``~``: the wrapper elaborates ``~A`` to
``A -> false``, and a goal the user wrote as ``~A`` is decomposed only by
``tactic neg``.  An ``elim`` step that applied Fellowship's own negation rule
is rewritten:

    elim.        (proving or refuting ~A)          ->  tactic neg.
    elim y.      (proving ~A in minimal logic)      ->  tactic neg y.

In classical and intuitionistic logic Fellowship's negation rule ignored a
name given to it, so ``elim y.`` proving ``~A`` there becomes ``tactic neg.``.

The script is run step by step, as at the prompt, and an ``elim`` the
wrapper refuses at a negation is replaced and run again; nothing else
changes.  Usage:

    python tools/migrate_negation.py [--write] FILE...

Without ``--write`` the changes are printed, one line each; with it the
files are rewritten in place.
"""

from __future__ import annotations

import os
import re
import sys

os.environ.setdefault("FSP_MACHINE", "1")
os.environ.setdefault("ACDC_NO_RENDER", "1")
os.environ.setdefault("ACDC_NO_OPEN", "1")

_REFUSAL = re.compile(r"a negation, and `tactic neg` (proves|refutes) it")


def _offset(text: str, line: int, col: int) -> int:
    """The index in ``text`` of a 1-based line and column."""
    lines = text.splitlines(keepends=True)
    return sum(len(l) for l in lines[: line - 1]) + col - 1


def replacement(command: str, side: str, minimal: bool) -> str:
    words = command.split()
    if side == "proves" and minimal and len(words) == 2:
        return f"tactic neg {words[1]}"
    return "tactic neg"


def migrate(session, path: str):
    """[(line, old, new)] for the script at ``path``, run in ``session``."""
    from wrap.interpreter import Interpreter
    from wrap.syntax import parse, parse_units

    text = open(path, encoding="utf-8").read()
    session.new_document()
    interpreter = Interpreter(session, live=True)
    interpreter.base_dir = os.path.dirname(os.path.abspath(path))
    changes = []
    for item in parse_units(text):
        outcome = interpreter.execute(item)
        match = _REFUSAL.search(outcome.message or "") if outcome.status == "refused" else None
        if match is not None:
            new = replacement(item.text, match.group(1), session.doc.minimal)
            retry = interpreter.execute(parse(new, item.span))
            if retry.status != "ok":
                print(f"{path}:{item.span.line}: `{new}` refused too: {retry.message}",
                      file=sys.stderr)
                continue
            changes.append((item.span, item.text, new))
        if outcome.status == "fatal":
            break                       # past a `%stop` the script goes on: it is migrated too
    return text, changes


def rewrite(text: str, changes) -> str:
    for span, old, new in sorted(changes, key=lambda c: (c[0].line, c[0].col), reverse=True):
        start = _offset(text, span.line, span.col)
        end = _offset(text, span.end_line, span.end_col)       # the final "."
        assert " ".join(text[start:end].split()) == " ".join(old.split()), (span, old)
        text = text[:start] + new + text[end:]
    return text


def main(argv):
    write = "--write" in argv
    paths = [a for a in argv if a != "--write"]
    from wrap.cli import setup_prover
    session = setup_prover()
    try:
        for path in paths:
            text, changes = migrate(session, path)
            for span, old, new in changes:
                print(f"{path}:{span.line}: {old}.  ->  {new}.")
            if write and changes:
                with open(path, "w", encoding="utf-8") as fh:
                    fh.write(rewrite(text, changes))
    finally:
        session.close()


if __name__ == "__main__":
    main(sys.argv[1:])
