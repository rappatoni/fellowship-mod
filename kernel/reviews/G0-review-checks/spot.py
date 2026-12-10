"""Independent spot replay of certificates (review G0): runs fsp in compile mode on the
certificate and compares the human-readable output with the expected lines.  Does not
use kernel/tools/replay_cert.py."""
import json, os, random, re, subprocess, sys
K = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", ".."))
FSP = f"{K}/wrap/fellowship/fsp"
def run(path):
    env = dict(os.environ, FSP_MACHINE="0")
    p = subprocess.run([FSP, "-ascii", "-c", path], capture_output=True, text=True, env=env, timeout=120, cwd=os.path.dirname(__file__))
    return p.stdout + p.stderr
def check(d, cid):
    path = f"{K}/kernel/{d}/certs/{cid}.fsp"
    text = open(path).read()
    hdr = dict()
    exp_sites, refused = [], None
    for m in re.finditer(r"^\(\* (.*?) \*\)$", text, re.M):
        line = m.group(1)
        if line.startswith("expected-term: "): hdr["term"] = line[len("expected-term: "):]
        elif line.startswith("expected-site: "): exp_sites.append(line[len("expected-site: "):].split(" ", 3))
        elif line.startswith("refused: ") and refused is None: refused = line[len("refused: "):]
        elif line.startswith("outcome: "): hdr["outcome"] = line[len("outcome: "):]
    cmds = [l for l in text.splitlines() if l and not l.startswith("(*")]
    closing = None
    body = text
    while cmds and cmds[-1].strip() in ("discard theorem.", "discard all."):
        closing = cmds.pop().strip()
    if closing:
        body = "\n".join(l for l in text.splitlines() if l.strip() not in ("discard theorem.", "discard all.")) + "\n"
        path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "tmp_%s.fsp" % cid)
        open(path, "w").write(body)
    out = run(path)
    if closing: os.unlink(path)
    blocks = re.split(r"fsp < \n", out)
    terms = []
    for b in blocks:
        m = re.search(r"Proof term: \n\s+(\S.*)\n", b)
        if m: terms.append(m.group(1).strip())
    problems = []
    last = terms[-1] if terms else None
    if refused:
        t0 = next(i for i, c in enumerate(cmds) if re.match(r"(anti)?theorem\b", c))
        n0 = int(re.search(r"step (\d+)", refused).group(1))
        if t0 + n0 + 1 < len(cmds):
            hdr.pop("term", None); exp_sites = []; last = None   # went on after the refusal
    if hdr.get("term") is not None and last != hdr["term"]:
        problems.append(f"TERM differs:\n   exp {hdr['term'][:300]}\n   got {str(last)[:300]}")
    if hdr["outcome"] == "proved":
        if not re.search(r"\b\S+ defined\.\s*\n\s*\nfsp < \n\s*> EOF!", out): problems.append("no '<name> defined.' before EOF")
    if refused:
        msg = refused.split("`: ", 1)[1]
        # the refusal must be the last thing fsp did (compile mode stops at the first error)
        m = re.search(r"step (\d+) `(.*?)`", refused, re.S)
        t = next(i for i, c in enumerate(cmds) if re.match(r"(anti)?theorem\b", c))
        n = int(m.group(1))
        if t + n >= len(cmds) or cmds[t + n].strip() != m.group(2).strip():
            problems.append(f"refused step {n} is not the command named: {cmds[t+n] if t+n < len(cmds) else None!r} vs {m.group(2)!r}")
        if len(blocks) - 1 != t + n + 1:
            problems.append(f"fsp stopped after {len(blocks)-1} replies, the recorded refusal is command {t+n+1}")
        flat = " ".join(blocks[-1].split())
        if " ".join(msg.split())[:80] not in flat:
            problems.append(f"REFUSAL text differs: recorded {msg[:100]!r}; fsp said {flat[:160]!r}")
    else:
        if "error" in out.lower() and "Parse error" in out: problems.append("unexpected parse error")
        if not out.rstrip().endswith("EOF!"): problems.append("did not reach EOF: " + out[-200:].replace("\n", " | "))
    # sites: every expected site number is an open site of the final term, of the right kind and side
    if last:
        for num, kind, side, prop in exp_sites:
            mark = "!" if kind == "delegation" else "?"
            tok = (mark + num) if side == "rhs" else (num + mark)
            pat = (r"(?<![\w])" + re.escape(tok) + r"(?![\w.])") if side == "rhs" else (r"(?<![\w?!])(?<!\d\.)" + re.escape(tok) + r"(?![\w])")
            if not re.search(pat, last):
                problems.append(f"SITE {num} {kind} {side} not in the final term")
        n_sites = len(re.findall(r"(?<![\w])[?!]\d+(?:\.\d+)*(?![\w.])", last)) + len(re.findall(r"(?<![\w?!])(?<!\d\.)\d+(?:\.\d+)*[?!](?![\w])", last))
        if n_sites != len(exp_sites):
            problems.append(f"site count: expected {len(exp_sites)}, the final term has {n_sites}")
    return hdr["outcome"], len(cmds), len(blocks) - 1, problems
if __name__ == "__main__":
    d = sys.argv[1]; ids = sys.argv[2:]
    bad = 0
    for cid in ids:
        outcome, ncmd, nrep, problems = check(d, cid)
        problems = [p for p in problems if p]
        print(f"{cid} {outcome:14s} cmds={ncmd:4d} replies={nrep:4d} {'OK' if not problems else 'PROBLEM'}")
        for p in problems: print("   ", p)
        bad += bool(problems)
    print("problems:", bad, "of", len(ids))
