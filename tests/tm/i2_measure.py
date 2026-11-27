"""I2 measured, run from the repository root with the AIDA_TM_* variables
of tmlib.py set: ``.venv/bin/python tests/tm/i2_measure.py``.

I2 measured (tasks.org aida-referents-i2-measure): does every pronoun that
borrows an identified ! name take what the identification says?  For each
document: the ! choice arguments' kept readings (an identification when the
reading is not the argument's own individual) and the ? choice arguments'
kept readings; a borrower taking !n of X while X identified !n with v is a
counterexample."""
import re, sys, glob, warnings
sys.path.insert(0, "."); sys.path.insert(0, "tests"); sys.path.insert(0, "tests/tm")
from pathlib import Path
from wrap.cli import setup_prover
from wrap.service import Service
from pres.gen import pres_str
import tmlib
from corpus import CASES

def docs():
    for path in sorted(glob.glob("tests/discourse/*.fspy") + glob.glob("tests/anaphora/*.fspy")):
        yield path, Path(path).read_text()
    for c in CASES:
        if c.aida:
            try:
                yield f"corpus:{c.id}", tmlib.aida_document(c)[0]
            except Exception:
                pass
    # borrowing documents written for this check
    yield "extra:farmer-farmer-he", ("lk.\npipeline unfolded.\ndeclare iota : type.\ndeclare pedro : iota.\n"
        "declare farmer, sings : iota -> bool.\nargument pf : farmer [pedro].\nby default.\ndixi.\n"
        "argument a : [!a:iota] exists x:iota, farmer [x].\nelim [!a].\nby default.\ndixi.\n"
        "argument he : [?c:iota] exists x:iota, sings [x].\nelim [?c].\nby default.\ndixi.\n")
    yield "extra:man-man-he", ("lk.\npipeline unfolded.\ndeclare iota : type.\n"
        "declare man, walks, whistles : iota -> bool.\n"
        "argument first : [!a:iota] exists x:iota, man [x] - ~walks [x].\nelim [!a].\nby default.\ndixi.\n"
        "argument second : [!b:iota] exists x:iota, man [x] - ~walks [x].\nelim [!b].\nby default.\ndixi.\n"
        "argument he : [?c:iota] exists x:iota, whistles [x].\nelim [?c].\nby default.\ndixi.\n")

HEAD = re.compile(r"^\s*(argument|counterargument)\s+(\w+)\s*:\s*\[([^\]]*)\]")
ELIM = re.compile(r"^\s*elim\s+\[([!?]\w+)\]\s*\.")
total = borrowers = counter = 0
rows = []
for label, text in docs():
    args = []                                  # (name, its choices in elim order)
    for line in text.splitlines():
        m = HEAD.match(line)
        if m:
            args.append((m.group(2), []))
            continue
        e = ELIM.match(line)
        if e and args:
            args[-1][1].append(e.group(1))
    args = [(name, refs) for name, refs in args if refs]
    if not args:
        continue
    prover = setup_prover(); svc = Service.of(prover); svc.set_pipeline("unfolded")
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            if not svc.check(text).ok:
                continue
            kept = {}
            for name, refs in args:
                try:
                    nf = pres_str(svc.evaluate(svc.target(name)).normal_form)
                except Exception:
                    continue
                kept[name] = (refs, re.findall(r"\(([!?]?\w+),", nf))
    finally:
        prover.close()
    ident = {}
    for name, (refs, picks) in kept.items():
        own = [r for r in refs if r.startswith("!")]
        for r, v in zip(own, picks):
            if v != r and not v.startswith(r + "_"):
                ident[r] = (name, v)
    total += 1
    for name, (refs, picks) in kept.items():
        for r, v in zip(refs, picks):
            if not r.startswith("?"):
                continue
            base = re.sub(r"_\d+$", "", v)
            if base in ident:
                borrowers += 1
                owner, what = ident[base]
                ok = False                       # took the name, not what it was identified with
                counter += 1
                rows.append((label, name, v, f"{base} identified with {what} by {owner}"))
            elif v in {w for _o, w in ident.values()}:
                borrowers += 1
                rows.append((label, name, v, "took the identified individual itself (ok)"))
print(f"documents with referents: {total}; pronouns meeting an identification: {borrowers}; "
      f"counterexamples: {counter}")
for r in rows:
    print("  ", *r)
