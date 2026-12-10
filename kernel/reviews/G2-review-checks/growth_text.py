"""Reviewer's growth check: generated closed proofs of four shapes at doubling sizes, checked by
`aida-kernel check` (parse + read + check, one process per file), five runs each; ms and us/node."""
import pathlib, subprocess, time, statistics, sys
K = "/tmp/g2-fable/kernel/target/release/aida-kernel"
out = pathlib.Path("/tmp/g2-fable/growth"); out.mkdir(exist_ok=True)
def cert(name, decls, stmt, side, term):
    p = out / f"{name}.cert"
    p.write_text("\n".join(["aida-certificate 1", f"id {name}", "logic lk full", *decls, f"statement {stmt}", f"side {side}", f"term {term}", "verdict accepted strict"]) + "\n")
    return p
def lam_chain(n):      # \x1:A....\xn:A.x1 against A -> ... -> A : n hypotheses in scope
    return cert(f"lam-{n}", ["declare A : bool."], "theorem t : (" + "A -> " * n + "A).", "proof",
                "".join(f"\\x{i}:A." for i in range(1, n)) + f"\\x{n}:A.x1"), n + 1
def cut_chain(n):      # ;:k1:A.<;:k2:A.<..<a:A:kn>..:A:k2>:A:k1> : n conclusions in scope
    t = "a"
    for i in range(n, 0, -1):
        t = f";:k{i}:A.<{t}:A:k{i}>"
    t = "\\h:A." + t   # keeps the outer cut from being read as a statement wrapper
    return cert(f"cut-{n}", ["declare A : bool.", "declare a : (A)."], "theorem t : (A -> A).", "proof", t), 2 * n + 2
def fo_chain(n):       # forall x1:N,...,forall xn:N, P x1 from ax : forall y:N, P y : n variables, n instances
    stmt = "theorem t : (" + "".join(f"forall x{i}:N, " for i in range(1, n + 1)) + "P [x1])."
    t = "".join(f"\\y{i}:N." for i in range(1, n + 1)) + ";:k:P y1.<ax:forall y:N,P y:y1*k>"
    return cert(f"fo-{n}", ["declare N : type.", "declare P : N -> bool.", "declare ax : (forall y:N, P [y])."], stmt, "proof", t), n + 4
def app_chain(n):      # x1*x2*...*xn*k refuting A -> ... -> A -> A, with n axioms of A: n siblings
    t = "\\h:" + "(" * 0 + "A->" * n + "A" + ".;:k:A.<h:" + "A->" * n + "A:" + "a*" * n + "k>"
    return cert(f"app-{n}", ["declare A : bool.", "declare a : (A)."], "theorem t : ((" + "A -> " * n + "A) -> A).", "proof", t), 2 * n + 4
for make in (lam_chain, cut_chain, fo_chain, app_chain):
    for n in (5000, 10000, 20000, 40000, 80000):
        path, nodes = make(n)
        times = []
        for _ in range(5):
            t0 = time.perf_counter()
            p = subprocess.run([K, "check", str(path)], capture_output=True, text=True)
            times.append(time.perf_counter() - t0)
            if p.returncode or "accepted strict" not in p.stdout:
                print(path.name, "NOT ACCEPTED:", (p.stdout + p.stderr)[:300]); break
        else:
            m = statistics.median(times)
            print(f"{path.name:14} nodes {nodes:7} median {m*1000:9.1f} ms  min {min(times)*1000:9.1f}  max {max(times)*1000:9.1f}  {m/nodes*1e6:7.2f} us/node", flush=True)
