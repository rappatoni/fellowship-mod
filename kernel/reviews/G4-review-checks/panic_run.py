"""Calls the three functions of the test build; each in a process of its own."""
import subprocess, sys
if len(sys.argv) > 1:
    import aida_kernel
    try:
        print("returned", getattr(aida_kernel, sys.argv[1])())
    except BaseException as e:
        print(f"{type(e).__name__}: {e}")
    # the interpreter goes on, and the module still works
    print("afterwards:", aida_kernel.parse_wrapper_tree("A -> B", "prop"))
else:
    for f in ("boom", "boom_attached", "overflow"):
        p = subprocess.run([sys.executable, __file__, f], capture_output=True, text=True, timeout=300)
        print(f"{f}: exit {p.returncode}\n  stdout: {p.stdout.strip()}\n  stderr: {p.stderr.strip()[-300:]}")
