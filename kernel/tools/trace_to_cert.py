#!/usr/bin/env python3
"""The kernel's certificates from the step traces (G0 review, amendment 2; SPEC Part E.1).

    kernel/tools/trace_to_cert.py CORPUS_DIR [ID ...]

For each attempt of CORPUS_DIR (``traces/<id>.jsonl``) writes
``certs/<id>.cert``: the logic, the environment, the statement, the
explicit term (every command with its formula), the verdict, and the open
sites with their sequents.

The explicit term is built from the trace alone.  Fellowship's term after a
step is the term before it with one site (the focused goal's) replaced by
the step's fragment; this tool carries an annotated copy of the term along
the same replacements.  The formula of the root command is the statement's;
the formula of the command a ``cut (P) x`` step makes is P as Fellowship
prints it in the new goals.  At the end, removing the formulas must give
Fellowship's final term byte for byte, or the certificate is not written.
Fellowship's printing is kept (SPEC Part C.3) except for commands, which
are written ``<t:P:e>``, or ``<t::e>`` where no formula is known (SPEC
Part C.4).

A site's kind is the one the term shows (``?m`` or ``!m``), which below a
delegated goal can differ from the goal's mark.  A refused step does not
change the term; it is listed with its code (SPEC Part D) for the
proof-state engine.  A term the wrapper sent is written in the kernel's
syntax with a verdict of its own (``sent-term-kernel``, ``sent-verdict``).  An attempt recorded from a corpus
script whose theorem carries a divergence directive (``(* divergence D-NN:
kernel refuses at step N with CODE *)`` or ``(* divergence D-NN: kernel
goals differ from step N *)``, DIVERGENCES.org) is marked as a listed
divergence: the verdict is the kernel's, and Fellowship's follows it.  A term the wrapper sent is listed too,
with its explicit form if it had one.  Exits 1 if any certificate fails.
"""
import json
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_corpus import goal_fields, goals_of, unquote

_TERM_SITE = re.compile(r"(?<![\w])([?!])(\d+(?:\.\d+)*)")
_CONTEXT_SITE = re.compile(r"(?<![\w?!])(?<!\d\.)(\d+(?:\.\d+)*)([?!])(?![\w])")
_CUT_FRAGMENT = re.compile(r"^;:('?)([^:]+):(.*)\.<\?(\S+)\|\|(\S+)\?>$", re.S)

#: Fellowship's wording -> SPEC Part D code (first match wins).
CODES = [
    (r"(?i)symbols? named .* already defined", "Name_clash"),
    (r"is neither in your hypothesis nor in your conclusion", "Hyp_ccl_match"),
    (r"This is not trivial", "Not_trivial"),
    (r"Where is the goal", "Goal_exists_false"),
    (r"There is only one goal", "No_switch"),
    (r"You need to specify", "Need_args"),
    (r"You don't need to specify any argument", "No_args"),
    (r"Nothing to do in minimal logic", "Minimal_undef"),
    (r"Cowardly refusing", "Elim_coward"),
    (r"Nothing to elim", "No_elim"),
    (r"Tut tut tut", "Instr_misuse"),
    (r"Only the first instructions can be used", "Too_late_logic_switch"),
    (r"Quid erat demonstrandum", "What_qed"),
    (r"This proof is about the discourse referent", "Referent_qed"),
    (r"^Symbol .* undefined", "Undefined"),
    (r"is not a function", "Not_a_fun"),
    (r"is not a predicate", "Not_a_pred"),
    (r"is not a boolean", "Prop_kind"),
    (r"is a proposition, not a sort", "Prop_not_sort"),
    (r"^Function .* cannot be applied", "Fun_apply_err"),
    (r"^Predicate .* cannot be applied", "Pred_apply_err"),
    (r"does not match the type", "Type_mismatch"),
    (r"The sort of the referent .* cannot be inferred", "Referent_sort"),
    (r"The referent .* is used with the sort", "Referent_conflict"),
    (r"is missing from the theorem's referent environment", "Referent_unlisted"),
    (r"a referent stands for an individual or a function|The referent \S+ has the sort", "Referent_kind"),
    (r"Parse error", "Parse_error"),
    (r"affine binder '_' leaked", "Affine_in_context_bug"),
    (r"the process ended", "Process_ended"),
]


class NotBuilt(Exception):
    pass


#: (certificate, site) where the kind the term shows differs from the goal's mark.
KIND_DIFFERS = []


ROOT = Path(__file__).resolve().parents[2]
_DIVERGENCE = re.compile(r"\(\* divergence (D-\d+): kernel (?:refuses at step (\d+) with (\w+)"
                         r"|goals differ from step (\d+)) \*\)")
_STATEMENT = re.compile(r"^(?:anti)?theorem\s+([^\s:]+)\s*:")


def divergences(script: Path) -> dict:
    """Map each marked theorem to its divergence, replay step, code and term checks."""
    out, pending, term_checks = {}, None, []
    for line in script.read_text(encoding="utf-8").splitlines():
        m = _DIVERGENCE.search(line)
        if m:
            pending = (m.group(1), int(m.group(2) or m.group(4)), m.group(3))
            continue
        check = re.fullmatch(r"\(\* (term-verdict|term-site-prop) (.*?) \*\)", line.strip())
        if check and pending:
            term_checks.append(f"{check[1]} {check[2]}")
        t = _STATEMENT.match(line)
        if t and pending:
            out[t.group(1)] = (*pending, tuple(term_checks))
            pending, term_checks = None, []
    return out


def divergence_of(header, sources):
    name = _STATEMENT.match(header["statement"])
    for src in sources:
        script = ROOT / src.split("#")[0]
        if name and script.exists():
            found = divergences(script).get(name.group(1))
            if found:
                return found
    return None


def code_of(message: str) -> str:
    for pattern, code in CODES:
        if re.search(pattern, message):
            return code
    return "Unknown"


def site_token(meta: str, kind: str, side: str) -> str:
    mark = "?" if kind == "goal" else "!"
    return mark + meta if side == "rhs" else meta + mark


def find_site(text: str, meta: str, kind: str, side: str):
    """The span of the site in a printed term; it occurs once.  Its number
    and side find it: below a delegated goal Fellowship's mark is not the
    term's (D-19), and site numbers are unique."""
    if side == "rhs":
        spans = [m.span() for m in _TERM_SITE.finditer(text) if m.group(2) == meta]
    else:
        spans = [m.span() for m in _CONTEXT_SITE.finditer(text) if m.group(1) == meta]
    if len(spans) != 1:
        raise NotBuilt(f"site {site_token(meta, kind, side)} occurs {len(spans)} times")
    return spans[0]


#: While the term is carried along the steps, the separator ``||`` of a
#: command whose formula is known is replaced by ``MARK k END``, k indexing
#: the formulas; the characters occur in no printed term.
MARK, END = "\x00", "\x01"
_MARKER = re.compile("\x00(\\d+)\x01")


def annotate_outer(fragment: str, formulas: list, formula: str) -> str:
    """Mark the formula of the one command of a fragment (the root
    wrapper, or what a cut makes)."""
    if fragment.count("||") != 1:
        raise NotBuilt(f"expected one command in {fragment[:80]!r}")
    formulas.append(formula)
    return fragment.replace("||", f"{MARK}{len(formulas) - 1}{END}")


def strip(text: str) -> str:
    """Fellowship's printing: every command written ``<t||e>``."""
    return _MARKER.sub("||", text)


def explicit(text: str, formulas: list) -> str:
    """The kernel's syntax: ``<t:P:e>``, and ``<t::e>`` without a formula.
    In Fellowship's printing ``||`` is only ever a command's separator."""
    return _MARKER.sub(lambda m: f":{formulas[int(m.group(1))]}:", text.replace("||", "::"))


def goals(state):
    out = []
    for goal in goals_of(state):
        g = goal_fields(goal)
        out.append({"meta": unquote(g.get("meta")), "kind": g.get("kind"), "side": g.get("side"),
                    "prop": unquote(g.get("active-prop")), "hyps": g.get("hyps") or [],
                    "ccls": g.get("ccls") or [], "env": g.get("env") or []})
    return out


def focused(state):
    index = int((state or {}).get("current-goal-index") or 0)
    gs = goals(state)
    return gs[index - 1] if 0 < index <= len(gs) else None


def explicit_term(header, steps, final):
    opened = header.get("opened") or {}
    fellowship = opened.get("proof-term")
    if not fellowship:
        raise NotBuilt("no opening term")
    first = goals(opened)
    if len(first) != 1:
        raise NotBuilt("the statement did not open one goal")
    formulas = []
    annotated = annotate_outer(fellowship, formulas, first[0]["prop"])     # the root command: the statement
    before = opened
    unknown = 0
    for i, step in enumerate(steps, 1):
        state = step["state"]
        if state.get("mode") == "idle" or state.get("lost"):
            break                       # qed, discard: the attempt has ended (idle prints the reset term)
        after = state.get("proof-term")
        if state.get("errors") or after is None or after == fellowship:
            if after is not None and after != fellowship:
                raise NotBuilt(f"step {i}: a refused step changed the term")
            if after is not None:
                before = state
            continue
        site = focused(before)
        if site is None:
            raise NotBuilt(f"step {i}: no focused goal before it")
        start, end = find_site(fellowship, site["meta"], site["kind"], site["side"])
        prefix, suffix = fellowship[:start], fellowship[end:]
        if not (after.startswith(prefix) and after.endswith(suffix) and len(after) >= len(prefix) + len(suffix)):
            raise NotBuilt(f"step {i} `{step['command']}`: the term changed outside the focused site")
        fragment = after[len(prefix):len(after) - len(suffix)]
        if step["command"].startswith("cut "):
            m = _CUT_FRAGMENT.match(fragment)
            if not m or m.group(4) != site["meta"] + ".1" or m.group(5) != site["meta"] + ".2":
                raise NotBuilt(f"step {i}: unexpected cut fragment {fragment[:80]!r}")
            new = {g["meta"]: g for g in goals(state)}
            if site["meta"] + ".1" not in new:
                raise NotBuilt(f"step {i}: the cut's goal {site['meta']}.1 is not listed")
            fragment = annotate_outer(fragment, formulas, new[site["meta"] + ".1"]["prop"])
        else:
            unknown += fragment.count("||")             # a command no AIDA step makes (D-09, D-10)
        a_start, a_end = find_site(annotated, site["meta"], site["kind"], site["side"])
        annotated = annotated[:a_start] + fragment + annotated[a_end:]
        fellowship, before = after, state
    goal_term = (final or {}).get("proof-term")
    if goal_term is not None and goal_term != fellowship:
        raise NotBuilt("the steps do not end at the attempt's final term")
    if strip(annotated) != fellowship:
        raise NotBuilt("removing the formulas does not give Fellowship's term")
    return explicit(annotated, formulas), fellowship, unknown


def term_kind(term: str, meta: str, side: str):
    """The kind of a site as the term shows it: ``?m``/``m?`` an obligation,
    ``!m``/``m!`` a delegation (SPEC Part B: below a delegated goal the
    goal's mark can differ)."""
    if side == "rhs":
        marks = [m.group(1) for m in _TERM_SITE.finditer(term) if m.group(2) == meta]
    else:
        marks = [m.group(2) for m in _CONTEXT_SITE.finditer(term) if m.group(1) == meta]
    if len(marks) != 1:
        return None
    return "obligation" if marks[0] == "?" else "delegation"


def sent_lines(sent: dict, steps: list) -> list:
    """A term the wrapper sent, in the kernel's syntax, with a verdict of
    its own: refused at the first step the replay refused, else accepted
    (G1 review, condition 4).  The wrapper's own spelling is kept too."""
    from kernel_syntax import formulas_of, kernel_text

    from core.ac.syntax import parse_proof_term
    lines = [f"sent-term {sent.get('term')}"]
    try:
        text = kernel_text(parse_proof_term(sent["term"]), formulas_of(sent.get("verbose") or ""))
    except Exception as e:                       # the wrapper's term does not parse or print
        return lines + [f"# the sent term has no kernel spelling: {type(e).__name__}: {str(e)[:200]}"]
    lines.append(f"sent-term-kernel {text}")
    for i, step in enumerate(steps, 1):
        errors = step["state"].get("errors") or []
        if errors:
            lines.append(f"sent-verdict refused {code_of(errors[0])} at step {i}")
            return lines
    lines.append("sent-verdict accepted")
    return lines


def sequent(entries):
    """Visible entries of a goal's hypotheses, conclusions or variables, as
    name:proposition (or name:sort), most recent first."""
    out = []
    for entry in entries:
        f = {pair[0]: unquote(pair[1]) for pair in entry if isinstance(pair, list) and len(pair) == 2}
        if f.get("visible", "t") != "t":
            continue
        out.append(f"{f.get('name')}:{f.get('prop') or f.get('sort')}")
    return ", ".join(out)


def outside_elimination(header, steps):
    """The first successful elim of a conjunction/disjunction, including in compact traces.

    Fellowship parenthesises quantifiers in strict subformulas (SPEC C.3).
    On the focused printed goal the loosest top-level operator is principal.
    Merely mentioning a conjunction or disjunction does not use its proof rules.
    """
    before = header.get("opened") or {}
    for number, step in enumerate(steps, 1):
        after = step["state"]
        if (re.match(r"^elim(?:\s|\.)", step["command"]) and not after.get("errors")
                and after.get("mode") in {"subgoals", "success"}):
            site = focused(before)
            if site:
                prop = site["prop"]
                if ("/\\" in prop or "\\/" in prop) and not re.match(r"^(forall|exists)\b", prop):
                    ops, depth = set(), 0
                    for token in re.findall(r"->|/\\|\\/|-|[()]", prop):
                        if token == "(":
                            depth += 1
                        elif token == ")":
                            depth -= 1
                        elif depth == 0:
                            ops.add(token)
                    if ops and not ops.intersection({"-", "->"}):
                        kind = "disjunction" if "\\/" in ops else "conjunction"
                        return f"fragment outside {kind} at step {number}"
        before = after
    return None


def certificate(header, steps, final, sources=()):
    term, fellowship, unknown = explicit_term(header, steps, final)
    divergence = divergence_of(header, sources)
    logic = header["logic"]
    lines = ["aida-certificate 1", f"id {header['id']}",
             f"logic {'lj' if logic['lj'] else 'lk'} {'minimal' if logic['minimal'] else 'full'}",
             *header["env"], f"statement {header['statement']}", f"side {header['side']}", "term-origin fellowship", f"term {term}"]
    sites = goals(final) if final else []
    proved = header.get("end") == "qed"
    fellowship_verdict = "accepted" + (" strict" if proved and not sites else "")
    if unknown:
        lines.append(f"verdict refused Outside_fragment ({unknown} command(s) of no AIDA step)")
    elif divergence and divergence[2]:
        d_id, step, code, _ = divergence
        lines.append(f"verdict refused {code} at step {step}")
        lines.append(f"divergence {d_id} fellowship {fellowship_verdict}")
    else:
        lines.append(f"verdict {fellowship_verdict}")
        if divergence:
            lines.append(f"divergence {divergence[0]} goals differ from step {divergence[1]}")
    outside = outside_elimination(header, steps)
    if outside and not unknown:
        lines.append(outside)
    if divergence:
        lines.extend(divergence[3])
    for s in sites:
        mark = "obligation" if s["kind"] == "goal" else "delegation"
        kind = term_kind(fellowship, s["meta"], s["side"]) or mark
        if kind != mark:
            KIND_DIFFERS.append((header["id"], s["meta"]))
        lines.append(f"site {s['meta']} {kind} "
                     f"{'right' if s['side'] == 'rhs' else 'left'} : hyps {sequent(s['hyps'])} ; "
                     f"ccls {sequent(s['ccls'])} ; vars {sequent(s['env'])} ; {s['prop']}")
    for i, step in enumerate(steps, 1):
        state = step["state"]
        errors = state.get("errors") or ([f"the process ended: {state['lost']}"] if state.get("lost") else [])
        if errors:
            lines.append(f"refused-step {i} {code_of(errors[0])} `{step['command']}` : {errors[0]}")
    if header.get("sent"):
        lines += sent_lines(header["sent"], steps)
    return "\n".join(lines) + "\n"


def main() -> int:
    if len(sys.argv) < 2:
        print(__doc__)
        return 2
    corpus = Path(sys.argv[1])
    ids = sys.argv[2:] or sorted(p.stem for p in (corpus / "traces").glob("*.jsonl"))
    (corpus / "certs").mkdir(exist_ok=True)
    sources = {}
    if (corpus / "index.jsonl").exists():
        for line in (corpus / "index.jsonl").read_text(encoding="utf-8").splitlines():
            e = json.loads(line)
            sources[e["id"]] = e.get("corpus_src", [])
    written, failed, outside, marked = 0, [], 0, 0
    for cid in ids:
        lines = (corpus / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines()
        header, steps, final = json.loads(lines[0]), [json.loads(l) for l in lines[1:-1]], json.loads(lines[-1])
        final = final.get("final", final) if isinstance(final, dict) else None
        try:
            text = certificate(header, steps, final, sources.get(cid, []))
        except NotBuilt as e:
            failed.append((cid, str(e)))
            continue
        outside += "Outside_fragment" in text
        marked += "\ndivergence " in text
        (corpus / "certs" / f"{cid}.cert").write_text(text, encoding="utf-8")
        written += 1
    for cid, why in failed:
        print(f"FAIL {cid}: {why}")
    sent = sum(1 for cid in ids if (corpus / "certs" / f"{cid}.cert").exists()
               and "sent-term-kernel " in (corpus / "certs" / f"{cid}.cert").read_text(encoding="utf-8"))
    print(f"{written} certificate(s) written ({outside} outside the fragment, {marked} listed divergences, "
          f"{sent} with a sent term in the kernel's syntax), {len(failed)} failed; "
          f"{len(KIND_DIFFERS)} site(s) whose kind in the term differs from the goal's mark "
          f"in {len({c for c, _ in KIND_DIFFERS})} certificate(s)")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
