"""Gate G4, reviewer's check (Claude Fable 5.2): the module `aida_kernel` on very deep and
odd inputs, and whether it holds the interpreter while it works.

    python module_checks.py            # every case in a process of its own; a table
    python module_checks.py --case N   # one case

A case passes if the process ends normally: the call returned, or raised a Python exception.
A process ended by a signal is a crash of the interpreter.
"""

from __future__ import annotations

import subprocess
import sys
import threading
import time

HEAD = "aida-certificate 1\nid deep\nlogic lk full\n"


def cert(decls, statement, term, side="proof"):
    return HEAD + "".join(d + "\n" for d in decls) + f"statement theorem t : ({statement}).\nside {side}\nterm-origin caller\nterm {term}\n"


def call(f, *a):
    import aida_kernel
    t = time.perf_counter()
    try:
        r = getattr(aida_kernel, f)(*a)
        took = time.perf_counter() - t
        depth, cur = 0, r                            # the depth of the first spine, without recursion
        while isinstance(cur, tuple) and len(cur) > 1 and isinstance(cur[1], tuple):
            depth, cur = depth + 1, cur[1]
        if depth > 20:
            out = f"returned a tree whose first spine is {depth} deep"
        else:
            text = repr(r)
            out = "returned " + (text if len(text) < 90 else text[:60] + f"… ({len(text)} chars)")
        del r, cur                                   # releasing a deep tuple tree is Python's own work
        return f"{out}  [{took:.2f} s]"
    except BaseException as e:                       # noqa: BLE001
        out = f"{type(e).__name__}: {str(e)[:110]}"
    return f"{out}  [{time.perf_counter() - t:.2f} s]"


def wrapper_cases():
    for n in (20_000_000, 50_000_000):
        yield f"wrapper prop: A - A - … ({n} subtractions, left-nested, no bracket)", ("parse_wrapper_tree", "A" + " - A" * n, "prop")
        yield f"wrapper foterm: f a a … ({n} arguments)", ("parse_wrapper_tree", "f" + " a" * n, "foterm")
    for n in (100_000, 1_000_000, 5_000_000):
        yield f"wrapper prop: A -> A -> … ({n} arrows)", ("parse_wrapper_tree", "A" + " -> A" * n, "prop")
        yield f"wrapper prop: A - A - … ({n} subtractions, left-nested, no bracket)", ("parse_wrapper_tree", "A" + " - A" * n, "prop")
        yield f"wrapper prop: P a a … ({n} arguments, no bracket)", ("parse_wrapper_tree", "P" + " a" * n, "prop")
        yield f"wrapper foterm: f a a … ({n} arguments)", ("parse_wrapper_tree", "f" + " a" * n, "foterm")
        yield f"wrapper prop: ~~…A ({n} negations)", ("parse_wrapper_tree", "~" * n + "A", "prop")
        yield f"wrapper sort: N -> N -> … ({n})", ("parse_wrapper_tree", "N" + " -> N" * n, "sort")
        yield f"wrapper term: x*x*…*k as a context ({n})", ("parse_wrapper_tree", "x*" * n + "k", "context")
        yield f"wrapper term: {n} λ", ("parse_wrapper_tree", "\\x:A." * n + "x", "term")
        yield f"wrapper term: {n} nested μ", ("parse_wrapper_tree", "μk:A.<" * n + "x" + "||k>" * n, "term")
        yield f"wrapper prop: {n} brackets", ("parse_wrapper_tree", "(" * n + "A" + ")" * n, "prop")
        yield f"wrapper prop: forall with {n} names", ("parse_wrapper_tree", "forall " + ",".join(["x"] * n) + ":N, P", "prop")
        yield f"wrapper term: a site numbered 1.1.… ({n} parts)", ("parse_wrapper_tree", "?1" + ".1" * n, "term")


def kernel_cases():
    A = ["declare A : bool.", "declare N : type.", "declare a : N.", "declare f : N -> N.", "declare P : N -> bool.",
         "declare Q : N -> N -> bool."]
    for n in (30_000, 99_000, 1_000_000, 5_000_000):
        yield f"direct: statement A - A - … ({n}, left-nested, no bracket), term ?1", ("check_direct", cert(A, "A" + " - A" * n, "?1"))
        yield f"direct: statement A -> A -> … ({n}), term ?1", ("check_direct", cert(A, "A" + " -> A" * n, "?1"))
        yield f"direct: statement ~~…A ({n}), term ?1", ("check_direct", cert(A, "~" * n + "A", "?1"))
        yield f"direct: statement of {n} brackets, term ?1", ("check_direct", cert(A, "(" * n + "A" + ")" * n, "?1"))
        yield f"direct: {n} λ over A -> … -> A", ("check_direct", cert(A, "A -> " * n + "A", "".join(f"\\x{i}:A." for i in range(n)) + "x0"))
        yield f"direct: t*t*…*k, {n} long", ("check_direct", cert(A + ["declare ax : (A)."], "A -> " * n + "A", ";:r:(" + "A -> " * n + "A).<?1:" + "A -> " * n + "A:" + "ax*" * n + "2?>"))
        yield (f"direct: witness f (f (… a)) nested {n}, instance of a quantifier",
               ("check_direct", cert(A + ["declare ax : (forall x:N, P [x])."], "P [" + "f (" * n + "a" + ")" * n + "]",
                                     ";:k:P (" + "f (" * n + "a" + ")" * n + ").<ax:forall x:N, P x:(" + "f (" * n + "a" + ")" * n + ")*k>")))
        yield (f"direct: forall over a body of {n} arrows, instantiated",
               ("check_direct", cert(A + ["declare ax : (forall x:N, " + "P [x] -> " * n + "P [x])."], "P [a] -> " * n + "P [a]",
                                     ";:k:" + "P a -> " * n + "P a.<ax:forall x:N, " + "P x -> " * n + "P x:a*k>")))
        if n <= 30_000:                              # the time grows with the square (growth_args.py)
            yield (f"direct: predicate applied to {n} arguments in the statement (ill-sorted), term ?1",
                   ("check_direct", cert(A, "Q" + " [a]" * n, "?1")))
        yield f"certificate: {n} declarations", ("check_direct", cert([f"declare p{i} : bool." for i in range(n)], "p0 -> p0", "\\x:p0.x"))
    yield "direct: a NUL character in the term", ("check_direct", cert(A, "A -> A", "\\x:A.\0x"))
    yield "direct: carriage returns", ("check_direct", cert(A, "A -> A", "\\x:A.x").replace("\n", "\r\n"))
    yield "direct: the empty text", ("check_direct", "")
    yield "direct: a lone surrogate", ("check_direct", cert(A, "A -> A", "\\x:A.x\udc80"))
    yield "wrapper: a lone surrogate", ("parse_wrapper_tree", "A\udc80", "prop")
    yield "wrapper: no such start symbol", ("parse_wrapper_tree", "A", "nonsense")
    yield "wrapper: bytes, not text", ("parse_wrapper_tree", b"A", "prop")
    yield "direct: None", ("check_direct", None)


def lock_case():
    """While one thread is inside the kernel, does another thread of Python run?"""
    import aida_kernel
    A = ["declare A : bool."]
    n = 30_000
    c = cert(A, "A -> " * n + "A", "".join(f"\\x{i}:A." for i in range(n)) + "x0")
    ticks, stop = [0], [False]

    def spin():
        while not stop[0]:
            ticks[0] += 1
            time.sleep(0.0005)

    t = threading.Thread(target=spin)
    t.start()
    time.sleep(0.05)
    before = ticks[0]
    start = time.perf_counter()
    for _ in range(5):
        aida_kernel.check_direct(c)
    took = time.perf_counter() - start
    during = ticks[0] - before
    stop[0] = True
    t.join()
    # with the interpreter held, the other thread would not tick at all during the calls
    return f"5 checks took {took:.2f} s; the other thread ticked {during} times meanwhile (at most {int(took / 0.0005)})"


def threads_case():
    """Many threads at once: the same answers as one after the other."""
    import aida_kernel
    A = ["declare A : bool.", "declare B : bool."]
    certs = []
    for i in range(64):
        ok = i % 3
        certs.append(cert(A, "A -> " * (i + 1) + "A", "".join(f"\\x{j}:A." for j in range(i + 1)) + ("x0" if ok else "zz")))
    def answer(c):
        try:
            return aida_kernel.check_direct(c)
        except ValueError as e:
            return str(e)

    serial = [answer(c) for c in certs]
    out = [None] * len(certs)

    def work(k):
        for _ in range(50):
            out[k] = answer(certs[k])

    ts = [threading.Thread(target=work, args=(k,)) for k in range(len(certs))]
    [t.start() for t in ts]
    [t.join() for t in ts]
    return f"64 threads, 50 calls each: {'the same answers as serially' if out == serial else 'ANSWERS DIFFER'}"


CASES = dict(list(wrapper_cases()) + list(kernel_cases()))
SPECIAL = {"lock: another Python thread runs while the kernel works": lock_case,
           "threads: 64 threads call the module at once": threads_case}


def main():
    if len(sys.argv) > 2 and sys.argv[1] == "--case":
        name = sys.argv[2]
        print(SPECIAL[name]() if name in SPECIAL else call(*CASES[name]))
        return 0
    crashed = 0
    only = sys.argv[2] if len(sys.argv) > 2 and sys.argv[1] == "--only" else ""
    for name in [n for n in list(CASES) + list(SPECIAL) if only in n]:
        try:
            p = subprocess.run([sys.executable, __file__, "--case", name], capture_output=True, text=True, timeout=1200)
        except subprocess.TimeoutExpired:
            print(f"TIMEOUT  {name}", flush=True)
            continue
        if p.returncode < 0 or p.returncode > 1:
            crashed += 1
            print(f"CRASH    {name}: exit {p.returncode}; {p.stderr.strip()[-200:]}", flush=True)
        else:
            print(f"ok       {name}: {p.stdout.strip() or p.stderr.strip()[-200:]}", flush=True)
    print(f"{crashed} crash(es)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
