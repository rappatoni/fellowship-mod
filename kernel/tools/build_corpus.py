#!/usr/bin/env python3
"""Build the golden corpus from the recorder's raw files (kernel/PLAN.md, 6.1).

    kernel/tools/build_corpus.py RAW_DIR OUT_DIR

RAW_DIR is what ACDC_RECORD wrote (its raw/*.jsonl).  OUT_DIR receives:

- certs/<id>.fsp      one proof attempt as a Fellowship script: the logic,
                      the environment, the statement, every command sent,
                      and how it ended; what Fellowship answered is in
                      comments (expected term, sites, refusals).  A
                      person can replay it with ``fsp -ascii -c FILE``
                      (compile mode stops at the first refusal; the
                      closing ``discard theorem.``, which compile mode
                      does not parse, is a comment line).
- traces/<id>.jsonl   the same attempt step by step: a header, then each
                      command with the state Fellowship returned.
- index.jsonl         one line per attempt: its features and outcome.
- toplevel.jsonl      refused commands outside proof attempts.
- refusals.jsonl      every refusal, in an attempt or at the top level,
                      with its message, the id it is recorded under and
                      every source that recorded it (the census table of
                      SPEC Part D is made from it).
- COVERAGE.org        the coverage tables of the G0 packet.

Attempts are deduplicated by the hash of what determines Fellowship's
answers: logic, environment, statement, commands, and the term the
wrapper sent.  The format is the recording format of M0; kernel/SPEC.org
(Part E) fixes the certificate format the kernel reads.
"""
import collections
import hashlib
import json
import re
import sys
from pathlib import Path

FORMAT = "aida-certificate 0"
_AFFINE = re.compile(r"(\\|;:'?|μ'?|λ)_[:.]")
_QUANT = re.compile(r"\b(forall|exists)\b")
_APPLICATION = re.compile(r"[\w')]\s+[\w'(]")
_REFERENT = re.compile(r"[?!][A-Za-z_][A-Za-z0-9_']*")


def raw_lines(raw: Path):
    for path in sorted((raw / "raw").glob("*.jsonl")):
        with path.open(encoding="utf-8") as f:
            for line in f:
                if line.strip():
                    yield line


def load_notes(raw: Path):
    notes = collections.defaultdict(list)
    for line in raw_lines(raw):
        if line.startswith('{"type": "note"'):
            record = json.loads(line)
            notes[record["attempt"]].append(record)
    return notes


def records(raw: Path, kind: str):
    """The raw records of one kind, read one at a time (the raw files run
    to gigabytes); a line cut short by a killed process is skipped."""
    prefix = f'{{"type": "{kind}"'
    for line in raw_lines(raw):
        if line.startswith(prefix):
            try:
                yield json.loads(line)
            except json.JSONDecodeError:
                continue


def key_of(record) -> str:
    payload = {
        "logic": record["logic"], "env": record["env"], "statement": record["statement"],
        "commands": [s["command"] for s in record["steps"]], "end": record.get("end"),
        "sent": (record.get("sent") or {}).get("verbose"),
    }
    return hashlib.sha256(json.dumps(payload, sort_keys=True, ensure_ascii=False).encode()).hexdigest()


def goal_fields(goal):
    """A goal of the machine payload, ['goal', ['meta', '"1.1"'], ...], as a dict."""
    out = {}
    for item in goal[1:]:
        if isinstance(item, list) and item:
            out[item[0]] = item[1:] if len(item) > 2 or item[0] in ("hyps", "ccls", "env") else (
                item[1] if len(item) == 2 else None)
    return out


def unquote(text):
    return text[1:-1] if isinstance(text, str) and len(text) >= 2 and text[0] == '"' == text[-1] else text


def goals_of(state):
    """The goals of a state as a list: a payload with one goal gives the
    goal itself (wrap/backends/fellowship.py, ``state_from_sexp``)."""
    goals = (state or {}).get("goals") or []
    return [goals] if goals and goals[0] == "goal" else goals


def sites_of(state):
    sites = []
    for goal in goals_of(state):
        g = goal_fields(goal)
        sites.append({"meta": unquote(g.get("meta")), "kind": g.get("kind"), "side": g.get("side"),
                      "prop": unquote(g.get("active-prop"))})
    return sites


def first_word(command: str) -> str:
    word = command.strip().rstrip(".").split()
    if not word:
        return ""
    if word[0] == "by" and len(word) > 1:
        return "by " + word[1]
    if word[0] in ("discard", "machine") and len(word) > 1:
        return word[0] + " " + word[1]
    return word[0]


def features(record, notes):
    steps = record["steps"]
    final = record.get("final") or {}
    term = final.get("proof-term") or ""
    sent = record.get("sent") or {}
    # First-order: the attempt itself quantifies or applies a symbol to a
    # term - in its statement, its sites or its term (Fellowship prints an
    # application with a space, and nothing else with one) - whatever the
    # document declares.
    printed = [term, sent.get("term") or ""]
    for state in (record.get("opened"), final):
        for site in sites_of(state):
            printed.append(str(site["prop"]))
    first_order = bool(_QUANT.search(" ".join([record["statement"], *printed]))) or \
        "[" in record["statement"] or any(_APPLICATION.search(t) for t in printed)
    referents = bool(re.search(r":\s*[?!]", record["statement"])) or bool(
        re.search(r"[\[\s(,][?!][A-Za-z_]", record["statement"]))
    refused = [(i, s["command"], (s["state"].get("errors") or [""])[0])
               for i, s in enumerate(steps) if s["state"].get("errors")]
    result_notes = [n["result"] for n in notes.get(record["id"], [])]
    if record.get("end") == "process-ended":
        outcome = "crashed"
    elif record.get("end") == "qed":
        outcome = "proved"
    elif refused and sent:
        outcome = "rejected-term"
    elif refused:
        outcome = "refused-step"
    elif "shape-mismatch" in result_notes:
        outcome = "shape-mismatch"
    else:
        outcome = "accepted"
    sites = sites_of(final)
    tactics = collections.Counter(first_word(s["command"]) for s in steps)
    return {
        "side": record["side"],
        "logic": "lj" if record["logic"]["lj"] else "lk",
        "minimal": record["logic"]["minimal"],
        "fragment": "first-order" if first_order else "propositional",
        "referents": referents,
        "obligations": sum(1 for s in sites if s["kind"] == "goal"),
        "delegations": sum(1 for s in sites if s["kind"] == "delegation"),
        "affine": bool(_AFFINE.search(term) or _AFFINE.search(sent.get("term") or "")),
        "deny": any(e.lstrip().startswith("deny ") for e in record["env"]) or tactics.get("moxia", 0) > 0,
        "sent": sent.get("kind"),
        "outcome": outcome,
        "refused": [{"step": i, "command": c, "error": e} for i, c, e in refused],
        "end": record.get("end"),
        "steps": len(steps),
        "tactics": dict(tactics),
        "term_chars": len(term) or final.get("proof-term-omitted", 0),
    }


def comment(text: str) -> str:
    one_line = " ".join(str(text).split())
    return f"(* {one_line} *)"


def certificate(record, feats, sources) -> str:
    final = record.get("final") or {}
    sent = record.get("sent") or {}
    lines = [comment(FORMAT), comment(f"id: {feats['id']}"), comment(f"outcome: {feats['outcome']}"),
             comment(f"side: {feats['side']}; logic: {feats['logic']}{' minimal' if feats['minimal'] else ''}; "
                     f"fragment: {feats['fragment']}"),
             comment(f"first recorded by: {sources[0]}")]
    if final.get("proof-term"):
        lines.append(comment(f"expected-term: {final['proof-term']}"))
    elif final.get("proof-term-omitted"):
        lines.append(comment(f"expected-term: omitted ({final['proof-term-omitted']} chars); "
                             f"hash {unquote(final.get('proof-term-hash'))}"))
    for site in sites_of(final):
        lines.append(comment(f"expected-site: {site['meta']} {site['kind']} {site['side']} {site['prop']}"))
    if sent:
        lines.append(comment(f"sent-term ({sent.get('kind')}): {sent.get('term')}"))
        lines.append(comment(f"sent-term-explicit: {sent.get('verbose')}"))
    for r in feats["refused"]:
        lines.append(comment(f"refused: step {r['step'] + 1} `{r['command']}`: {r['error']}"))
    lines.append("lj." if record["logic"]["lj"] else "lk.")
    lines.append("minimal." if record["logic"]["minimal"] else "full.")
    lines.extend(record["env"])
    lines.append(record["statement"])
    for s in record["steps"]:
        command = s["command"]
        if command.startswith("machine "):
            continue
        # compile mode (fsp -c) does not parse `discard theorem.`: keep it
        # as a comment, so that a replay by hand ends cleanly
        lines.append(comment(command) if command.startswith("discard ") else command)
    if record.get("end") in ("exit", "discard-all"):
        lines.append(comment("discard theorem."))
    if record.get("end") == "process-ended":
        lines.append(comment("Fellowship ended at the last command."))
    return "\n".join(lines) + "\n"


def coverage(index, toplevel_count, used=None) -> str:
    def table(title, rows, header):
        out = [f"** {title}", "", "| " + " | ".join(header) + " |",
               "|" + "|".join("-" * (len(h) + 2) for h in header) + "|"]
        out += ["| " + " | ".join(str(c) for c in row) + " |" for row in rows]
        return "\n".join(out) + "\n"

    total = len(index)
    by = lambda *keys: collections.Counter(tuple(e[k] for k in keys) for e in index)
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from reference import pins
    labels = pins()
    recorded_with = "; ".join(f"{sha} ({labels.get(sha, 'NOT pinned')}; {', '.join(paths)})"
                              for sha, paths in (used or {}).items())
    parts = [f"#+title: Golden corpus coverage\n\nAI-generated by kernel/tools/build_corpus.py.\n"
             f"Recorded with fsp SHA-256 {recorded_with or 'unknown'}.\n\n"
             f"{total} distinct proof attempts; {toplevel_count} distinct refused top-level commands.\n"]
    rows = sorted(by("fragment", "logic", "minimal", "side", "outcome").items())
    parts.append(table("By fragment, logic, side and outcome",
                       [(*k[:2], "minimal" if k[2] else "full", *k[3:], n) for k, n in rows],
                       ["fragment", "logic", "minimal", "side", "outcome", "attempts"]))
    origins = collections.Counter(o for e in index for o in e.get("origins", []))
    parts.append(table("By origin (an attempt recorded from several counts once under each)",
                       sorted(origins.items()), ["origin", "attempts"]))
    feature_rows = []
    for name, test in [("discourse referents", lambda e: e["referents"]),
                       ("with obligations", lambda e: e["obligations"] > 0),
                       ("with delegations", lambda e: e["delegations"] > 0),
                       ("with both kinds of site", lambda e: e["obligations"] > 0 and e["delegations"] > 0),
                       ("affine binder", lambda e: e["affine"]),
                       ("denials in the environment, or moxia steps", lambda e: e["deny"]),
                       ("term sent by the wrapper", lambda e: bool(e["sent"])),
                       ("  of which type checks", lambda e: e["sent"] == "typecheck"),
                       ("  of which registered terms", lambda e: e["sent"] == "register"),
                       ("closed by qed (stored)", lambda e: e["outcome"] == "proved"),
                       ("refused step (rejection)", lambda e: e["outcome"] == "refused-step"),
                       ("rejected sent term", lambda e: e["outcome"] == "rejected-term"),
                       ("shape mismatch", lambda e: e["outcome"] == "shape-mismatch")]:
        selected = [e for e in index if test(e)]
        feature_rows.append((name, len(selected),
                             sum(1 for e in selected if e["fragment"] == "propositional"),
                             sum(1 for e in selected if e["fragment"] == "first-order")))
    parts.append(table("By feature", feature_rows, ["feature", "attempts", "propositional", "first-order"]))
    tactics = collections.Counter()
    attempts_with = collections.Counter()
    for e in index:
        tactics.update(e["tactics"])
        attempts_with.update(e["tactics"].keys())
    parts.append(table("Steps per command", [(k, n, attempts_with[k]) for k, n in tactics.most_common()],
                       ["command", "steps", "attempts using it"]))
    errors = collections.Counter(r["error"].split(":")[0][:60] for e in index for r in e["refused"])
    parts.append(table("Refusals in attempts, by message (first 60 characters)",
                       errors.most_common(), ["message", "steps"]))
    return "\n".join(parts)


def origin(source: str) -> str:
    """Where an attempt came from: a test, a script, a corpus script
    (census, rules), an ILTP problem, or a replay in another logic."""
    if source.startswith("variant:"):
        return "variant"
    if "corpus-full/generated/iltp/" in source or "/iltp-gen/" in source:
        return "iltp"
    if source.startswith("kernel/corpus-src/"):
        return "corpus-src"
    if source.startswith("kernel/tests/adversarial/"):
        return "adversarial"
    return "script" if source.split("#")[0].endswith(".fspy") else "test"


def binaries(raw: Path) -> dict:
    """{sha256: [path, ...]} of the Fellowship binaries the raw files say
    they were recorded with (wrap/backends/record.py, the meta record)."""
    found = collections.defaultdict(set)
    for line in raw_lines(raw):
        if line.startswith('{"type": "meta"') or line.startswith('{"fsp"'):
            record = json.loads(line)
            if record.get("type") == "meta":
                found[record.get("sha256")].add(record.get("fsp"))
    return {k: sorted(v) for k, v in found.items()}


def main() -> int:
    import argparse
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from reference import pins
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("raw", type=Path)
    ap.add_argument("out", type=Path)
    ap.add_argument("--allow-other-fsp", action="store_true",
                    help="build even if the raw files were recorded with another binary")
    args = ap.parse_args()
    raw, out = args.raw, args.out
    used = binaries(raw)
    if (not used or not set(used) <= set(pins())) and not args.allow_other_fsp:
        print(f"refusing: the raw files were recorded with {used or 'no recorded binary'}, "
              f"not only with pinned builds {list(pins())} (kernel/reference-fsp.sha256)", file=sys.stderr)
        return 1
    notes = load_notes(raw)
    (out / "certs").mkdir(parents=True, exist_ok=True)
    (out / "traces").mkdir(parents=True, exist_ok=True)
    index, sources, recorded, refusals = {}, collections.defaultdict(set), 0, []
    for record in records(raw, "attempt"):
        recorded += 1
        key = key_of(record)
        sources[key].add(record["source"])
        if key in index:
            continue
        cid = key[:16]
        feats = features(record, notes)
        feats.update(id=cid, first_source=record["source"])
        (out / "certs" / f"{cid}.fsp").write_text(certificate(record, feats, [record["source"]]),
                                                 encoding="utf-8")
        with (out / "traces" / f"{cid}.jsonl").open("w", encoding="utf-8") as trace:
            header = {k: record.get(k) for k in ("logic", "env", "statement", "side", "end", "sent", "opened")}
            header.update(id=cid, format="aida-trace 0")
            trace.write(json.dumps(header, ensure_ascii=False) + "\n")
            for step in record["steps"]:
                trace.write(json.dumps(step, ensure_ascii=False) + "\n")
            trace.write(json.dumps({"final": record.get("final")}, ensure_ascii=False) + "\n")
        index[key] = feats
        for i, step in enumerate(record["steps"]):
            errors = step["state"].get("errors") or []
            if step["state"].get("lost"):
                errors = [f"the process ended: {step['state']['lost']}"]
            if errors:
                refusals.append({"id": cid, "step": i + 1, "command": step["command"],
                                 "message": errors[0], "key": key})
    entries = []
    for key, feats in index.items():
        feats["sources"] = len(sources[key])
        feats["origins"] = sorted({origin(src) for src in sources[key]})
        feats["corpus_src"] = sorted(src for src in sources[key]
                                     if src.startswith(("kernel/corpus-src/", "kernel/tests/adversarial/")))
        entries.append(feats)
    with (out / "index.jsonl").open("w", encoding="utf-8") as f:
        for e in entries:
            f.write(json.dumps(e, ensure_ascii=False) + "\n")
    seen, refused, top_sources = {}, 0, collections.defaultdict(set)
    for t in records(raw, "toplevel"):
        refused += 1
        k = hashlib.sha256(json.dumps([t["logic"], t["env"], t["command"]], sort_keys=True).encode()).hexdigest()
        seen.setdefault(k, t)
        top_sources[k].add(t["source"])
    with (out / "toplevel.jsonl").open("w", encoding="utf-8") as f:
        for k, t in seen.items():
            f.write(json.dumps(dict(t, id=k[:16]), ensure_ascii=False) + "\n")
    with (out / "refusals.jsonl").open("w", encoding="utf-8") as f:
        for r in refusals:
            key = r.pop("key")
            f.write(json.dumps(dict(r, where="attempt", sources=sorted(sources[key])), ensure_ascii=False) + "\n")
        for k, t in seen.items():
            state = t["state"]
            message = (state.get("errors") or state.get("notes") or [state.get("lost", "")])[0]
            f.write(json.dumps({"id": k[:16], "where": "toplevel", "command": t["command"], "message": message,
                                "sources": sorted(top_sources[k])}, ensure_ascii=False) + "\n")
    (out / "COVERAGE.org").write_text(coverage(entries, len(seen), used), encoding="utf-8")
    print(f"{recorded} attempts recorded, {len(entries)} distinct; {refused} refused "
          f"top-level commands, {len(seen)} distinct -> {out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
