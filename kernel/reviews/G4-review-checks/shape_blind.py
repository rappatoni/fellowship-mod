"""Gate G4, reviewer's check: what `core/ac/kernel_tree.shape` cannot tell apart, and whether
the shadow machinery records a difference when there is one."""
import os, sys, tempfile
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
log = tempfile.mktemp(suffix=".jsonl")
os.environ["ACDC_SHADOW_LOG"] = log
from core.ac import kernel_tree, syntax

def types(x, seen=None, path="root"):
    """(path, exact type) of every leaf value"""
    out = []
    if isinstance(x, (str, int)) or x is None:
        return [(path, type(x).__name__)]
    if isinstance(x, (tuple, list)):
        out.append((path, type(x).__name__))
        for i, v in enumerate(x):
            out += types(v, seen, f"{path}[{i}]")
        return out
    import dataclasses, enum
    if isinstance(x, enum.Enum):
        return [(path, f"{type(x).__name__}.{x.name}")]
    items = [(f.name, getattr(x, f.name)) for f in dataclasses.fields(x)] if dataclasses.is_dataclass(x) else sorted(vars(x).items())
    for k, v in items:
        out += types(v, seen, f"{path}.{k}")
    return out

texts = [("forall x,y:N, P x [f y] -> ~A - -B", "prop"), ("μk:A.<\\x:A.x*?1.2:A||(f x) y*IN:B!>", "term"),
         ("(x:N).(?x,y)*k:A", "context"), ("(N -> M) -> type", "sort"), ("f (g ?x) y", "foterm")]
for text, start in texts:
    a, b = syntax._parse_lark(text, start), kernel_tree.parse(text, start)
    same = kernel_tree.shape(a) == kernel_tree.shape(b)
    ta, tb = types(a), types(b)
    diff = [(p, x, y) for (p, x), (_, y) in zip(ta, tb) if x != y]
    print(f"{start}: {text!r}: shape equal {same}; exact types differ at {diff[:6] or 'no place'}")

# does the shadow mode record a difference?  the kernel's reader replaced by one that reads `->` to the left
real = kernel_tree.parse
def wrong(text, start):
    t = real(text, start)
    from core.ac.prop import PBin
    if isinstance(t, PBin) and isinstance(t.right, PBin):
        return PBin(PBin(t.left, t.op, t.right.left), t.right.op, t.right.right)
    return t
kernel_tree.parse = wrong
os.environ["ACDC_PARSER"] = "shadow"
kernel_tree.MISMATCHES.clear()
syntax.parse("A -> B -> C", "prop")
syntax.parse("A -> B", "prop")
print("a reader that nests `->` to the left: mismatches kept", len(kernel_tree.MISMATCHES), "; log lines",
      len(open(log).read().splitlines()) if os.path.exists(log) else 0, "; counts", kernel_tree.COMPARED)
