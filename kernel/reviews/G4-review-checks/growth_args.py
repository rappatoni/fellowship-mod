"""Gate G4, reviewer's check: the time of a direct check against the number of arguments of
one application, and against the length of an un-bracketed chain of subtractions."""
import time, aida_kernel
HEAD = "aida-certificate 1\nid g\nlogic lk full\ndeclare A : bool.\ndeclare N : type.\ndeclare a : N.\n"
def run(decl, statement, term="?1"):
    c = HEAD + decl + f"statement theorem t : ({statement}).\nside proof\nterm-origin caller\nterm {term}\n"
    t = time.perf_counter()
    try:
        r = aida_kernel.check_direct(c)[0]
    except ValueError as e:
        r = str(e)[:50]
    return time.perf_counter() - t, r
for n in (1000, 2000, 4000, 8000, 16000):
    ill = run("declare Q : N -> N -> bool.\n", "Q" + " [a]" * n)
    well = run("declare Q : " + "N -> " * n + "bool.\n", "Q" + " [a]" * n)
    fo = run("declare f : " + "N -> " * n + "N.\ndeclare P : N -> bool.\n", "P [f" + " a" * n + "]")
    sub = run("", "A" + " - A" * n)
    print(f"{n:6d} arguments: ill-sorted predicate {ill[0]:.3f} s ({ill[1][:12]}); well-sorted predicate {well[0]:.3f} s ({well[1]}); "
          f"function {fo[0]:.3f} s ({fo[1]}); {n} subtractions {sub[0]:.3f} s ({sub[1]})", flush=True)
