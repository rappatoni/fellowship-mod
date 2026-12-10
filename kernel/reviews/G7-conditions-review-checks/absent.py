"""G7 conditions, reviewer: acdc when the kernel's module cannot be imported (a finder that
raises ModuleNotFoundError for it, as on a machine where `make kernel` skipped the build)."""
import importlib.abc, os, sys
sys.path.insert(0, os.getcwd())
class Absent(importlib.abc.MetaPathFinder):
    def find_spec(self, name, path, target=None):
        if name == "aida_kernel":
            raise ModuleNotFoundError("No module named 'aida_kernel'", name=name)
sys.meta_path.insert(0, Absent())
how = sys.argv[1]
if how == "service":
    from wrap.service import Service
    s = Service()
    print(s.check("declare A : bool.\ntheorem t : (A -> A).\nelim x.\naxiom x.\nqed.\n"))
else:
    sys.argv = ["acdc", "--script", "tests/debates.fspy"] + (["--backend", "fellowship"] if how == "fellowship" else [])
    from wrap.cli import main
    main()
