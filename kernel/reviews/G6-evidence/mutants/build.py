"""Build three isolated wrong Python modules on the Mini without installing them.

Run from the checkout with .venv/bin/python THIS_FILE EMPTY_OUTPUT_DIRECTORY.
"""
import os
import shutil
import subprocess
import sys
import zipfile
from pathlib import Path

root = Path.cwd()
out = Path(sys.argv[1]).resolve()
source = root / "kernel"
for case in ("fresh", "delta", "equal"):
    dest = out / case
    dest.mkdir(parents=True, exist_ok=False)
    for name in ("Cargo.toml", "Cargo.lock"):
        shutil.copy(source / name, dest / name)
    shutil.copytree(source / "crates", dest / "crates", ignore=shutil.ignore_patterns(".#*", "target", "__pycache__"))
    file = dest / "crates/aida-kernel/src/check.rs"
    src = file.read_text()
    if case == "fresh":
        old, new = "        self.fresh(x)\n    }\n\n    /// The binder", "        Ok(())\n    }\n\n    /// The binder"
    elif case == "delta":
        start = src.index("        if self.logic.classical", src.index("fn dropped"))
        end = src.index("\n    }", start)
        old, new = src[start:end], "        f(self)"
    else:
        old, new = "Some(p) if p == a => Ok(()),\n            Some(_) => self.fail(Error::NotTrivial),", "Some(_) => Ok(()),"
    assert src.count(old) == 1
    file.write_text(src.replace(old, new))
    subprocess.run([root / ".venv/bin/maturin", "build", "--release", "--offline", "-o", dest / "wheel"],
                   cwd=dest / "crates/aida-kernel-py", env=dict(os.environ, PYO3_PYTHON=sys.executable), check=True)
    with zipfile.ZipFile(next((dest / "wheel").glob("*.whl"))) as wheel:
        wheel.extractall(dest / "site")
