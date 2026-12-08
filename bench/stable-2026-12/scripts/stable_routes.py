"""Stable models of DIAMOND-format ADFs by several routes, compared exactly.

Usage: python3 -I stable_routes.py OUT.jsonl FILE.adf ... [--adf-bdd PATH] [--bass PATH]
                                   [--timeout S] [--repeat N]

Routes (all model sets sorted and compared with `naive_stm`, AIDA's call today):
  naive_stm      adf-bdd -q --lx --lib naive --stm          (generate-and-test)
  hybrid_stmng   adf-bdd -q --lx --lib hybrid --stmng       (nogood learning)
  red_stmng      grounded (naive --grd), fix the decided statements, simplify,
                 hybrid --stmng on the undecided rest, add the fixed values back
  bass           BAss --stable                              (fully symbolic)
  red_bass       the same reduction, BAss --stable on the rest
Times: median of N wall-clock runs (the reduced routes include the --grd call
and the Python simplification).  A route that times out once is not repeated.
"""
import argparse, json, os, re, statistics, subprocess, tempfile, time

TOK = re.compile(r"([TFtfu])\((\w+)\)")


# --- DIAMOND parsing and writing -------------------------------------------

def parse_formula(s):
    s = s.replace(" ", "")
    pos = 0

    def expr():
        nonlocal pos
        m = re.compile(r"(and|or|neg|c)\(").match(s, pos)
        if m:
            op = m.group(1); pos = m.end()
            if op == "c":
                v = s[pos]; pos += 2
                return ("const", v == "v")
            args = [expr()]
            while s[pos] == ",":
                pos += 1; args.append(expr())
            assert s[pos] == ")"; pos += 1
            return ("not", args[0]) if op == "neg" else (op, tuple(args))
        m = re.compile(r"\w+").match(s, pos)
        pos = m.end()
        return ("var", m.group(0))
    f = expr()
    assert pos == len(s), s
    return f


def read_adf(path):
    stmts, ac = [], {}
    for line in open(path):
        line = line.strip()
        if line.startswith("s("):
            stmts.append(line[2:-2])
        elif line.startswith("ac("):
            body = line[3:-2]
            name, f = body.split(",", 1)
            ac[name] = parse_formula(f)
    return stmts, ac


def fmt(f):
    tag = f[0]
    if tag == "const": return "c(v)" if f[1] else "c(f)"
    if tag == "var": return f[1]
    if tag == "not": return f"neg({fmt(f[1])})"
    parts = [fmt(g) for g in f[1]]
    out = parts[-1]
    for p in reversed(parts[:-1]):
        out = f"{tag}({p},{out})"
    return out


def write_adf(stmts, ac):
    fh = tempfile.NamedTemporaryFile("w", suffix=".adf", delete=False)
    fh.write("".join(f"s({s}).\n" for s in stmts) + "".join(f"ac({s},{fmt(ac[s])}).\n" for s in stmts))
    fh.close()
    return fh.name


def simp(f, val):
    tag = f[0]
    if tag == "const": return f
    if tag == "var": return ("const", val[f[1]]) if f[1] in val else f
    if tag == "not":
        g = simp(f[1], val)
        return ("const", not g[1]) if g[0] == "const" else ("not", g)
    gs = [simp(g, val) for g in f[1]]
    absorb, unit = (False, True) if tag == "and" else (True, False)
    if ("const", absorb) in gs: return ("const", absorb)
    gs = [g for g in gs if g != ("const", unit)]
    return ("const", unit) if not gs else gs[0] if len(gs) == 1 else (tag, tuple(gs))


# --- solver calls -----------------------------------------------------------

def call(cmd, timeout):
    t = time.perf_counter()
    try:
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return None, None, "timeout"
    dt = time.perf_counter() - t
    if r.returncode != 0:
        return None, dt, f"exit {r.returncode}: {r.stderr.strip()[:160]}"
    models = set()
    for line in r.stdout.splitlines():
        toks = TOK.findall(line)
        if toks:
            models.add(frozenset((a, m.upper()) for m, a in toks))
    return models, dt, None


def reduced(path, solver_cmd, a):
    """Grounded first, then the solver on the undecided rest."""
    t0 = time.perf_counter()
    grd, _, err = call([a.adf_bdd, "-q", "--lx", "--lib", "naive", "--grd", path], a.timeout)
    if err:
        return None, None, "grd " + err
    (g,) = grd
    val = {s: v == "T" for s, v in g if v != "U"}
    fixed = frozenset((s, "T" if v else "F") for s, v in val.items())
    stmts, ac = read_adf(path)
    rest = [s for s in stmts if s not in val]
    if not rest:
        return {fixed}, time.perf_counter() - t0, None
    sub = write_adf(rest, {s: simp(ac[s], val) for s in rest})
    try:
        models, _, err = call(solver_cmd + [sub], max(a.timeout - (time.perf_counter() - t0), 0.1))
    finally:
        os.unlink(sub)
    if err:
        return None, None, err
    return {m | fixed for m in models}, time.perf_counter() - t0, None


def timed(fn, repeat):
    first, dt, err = fn()
    if err:
        return first, dt, err
    times = [dt]
    for _ in range(repeat - 1):
        m, dt, err = fn()
        if err or m != first:
            return first, None, err or "nondeterministic"
        times.append(dt)
    return first, statistics.median(times), None


def selftest(a):
    """adf-bdd silently ignores --stmng under naive; make sure hybrid answers."""
    p = write_adf(["a", "b"], {"a": ("not", ("var", "b")), "b": ("not", ("var", "a"))})
    try:
        m, _, err = call([a.adf_bdd, "-q", "--lx", "--lib", "hybrid", "--stmng", p], 10)
        assert not err and len(m) == 2, f"hybrid --stmng self-test failed: {m} {err}"
        if a.bass:
            m, _, err = call([a.bass, "--stable", p], 10)
            assert not err and len(m) == 2, f"BAss self-test failed: {m} {err}"
    finally:
        os.unlink(p)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("out"); ap.add_argument("files", nargs="+")
    ap.add_argument("--adf-bdd", default="adf-bdd"); ap.add_argument("--bass")
    ap.add_argument("--timeout", type=float, default=60); ap.add_argument("--repeat", type=int, default=3)
    a = ap.parse_args()
    selftest(a)
    A = a.adf_bdd
    routes = {
        "naive_stm": lambda f: call([A, "-q", "--lx", "--lib", "naive", "--stm", f], a.timeout),
        "hybrid_stmng": lambda f: call([A, "-q", "--lx", "--lib", "hybrid", "--stmng", f], a.timeout),
        "red_stmng": lambda f: reduced(f, [A, "-q", "--lx", "--lib", "hybrid", "--stmng"], a),
    }
    if a.bass:
        routes["bass"] = lambda f: call([a.bass, "--stable", f], a.timeout)
        routes["red_bass"] = lambda f: reduced(f, [a.bass, "--stable"], a)
    with open(a.out, "w") as out:
        for f in a.files:
            stmts, _ = read_adf(f)
            grd, _, _ = call([A, "-q", "--lx", "--lib", "naive", "--grd", f], a.timeout)
            undec = None if grd is None else sum(v == "U" for _, v in next(iter(grd)))
            rec = {"file": os.path.relpath(f), "n": len(stmts), "undec": undec}
            results = {}
            for name, fn in routes.items():
                m, t, err = timed(lambda: fn(f), a.repeat)
                results[name] = m
                rec[name] = {"s": t, "err": err, "models": None if m is None else len(m)}
            ref = next((results[k] for k in routes if results[k] is not None), None)
            rec["agree"] = {k: (None if v is None or ref is None else v == ref) for k, v in results.items()}
            out.write(json.dumps(rec) + "\n"); out.flush()
            cells = "  ".join(f"{k} {'TIMEOUT' if rec[k]['err'] else '%.3fs/%d' % (rec[k]['s'], rec[k]['models'])}"
                              for k in routes)
            print(f"{rec['file'][-48:]:48s} n={rec['n']:4d} u={undec}  {cells}", flush=True)


if __name__ == "__main__":
    main()
