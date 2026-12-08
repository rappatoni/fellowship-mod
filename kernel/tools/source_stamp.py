"""Key the kernel's builds to the contents of its sources, not to file times.

cargo rebuilds what it finds older than its sources by modification time.  A tree copied with
the times kept (``rsync -a`` to the Mac Mini) can hold a source that changed in content but looks
older than the last build, and cargo then keeps the old binary: the Mac Mini's release
``aida-kernel`` was stale this way from G2 condition 4 to G4 (``kernel/reviews/G4-conditions.md``).

    python kernel/tools/source_stamp.py check NAME   # before building the artifact NAME
    python kernel/tools/source_stamp.py write NAME   # after building it

``check``: if the hash of the sources (every file under ``kernel/crates`` but build products,
``kernel/Cargo.toml``, ``kernel/Cargo.lock``) differs from all stamps in the shared target directory, the workspace's packages are cleaned (``cargo clean -p ...``, debug and release, and
maturin's folder) and every stamp is removed, so the next builds start from the sources.
``write``: stamps the current hash for NAME.  NAME is ``cli`` (``make kernel-check``) or
``module`` (``make kernel``).  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import sys
from pathlib import Path

KERNEL = Path(__file__).resolve().parents[1]
TARGET = KERNEL / "target"
PACKAGES = ["aida-kernel", "aida-elab", "aida-proofstate", "aida-kernel-cli", "aida-kernel-py"]


def sources_hash() -> str:
    h = hashlib.sha256()
    files = [KERNEL / "Cargo.toml", KERNEL / "Cargo.lock"]
    files += sorted(p for p in (KERNEL / "crates").rglob("*")
                    if p.is_file() and "target" not in p.relative_to(KERNEL).parts)
    for p in files:
        if p.exists():
            h.update(str(p.relative_to(KERNEL)).encode() + b"\0" + p.read_bytes() + b"\0")
    return h.hexdigest()


def stamp(name: str) -> Path:
    return TARGET / f".aida-sources-{name}.sha256"


def main(argv=None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if len(args) != 2 or args[0] not in ("check", "write"):
        print(__doc__)
        return 2
    action, name = args
    current = sources_hash()
    if action == "write":
        TARGET.mkdir(exist_ok=True)
        stamp(name).write_text(current + "\n")
        return 0
    found = stamp(name).read_text().strip() if stamp(name).exists() else None
    # Both builds share cargo products. Cleaning for the first build invalidates all old
    # stamps; a completed build for these sources means the shared target is already clean.
    if any(p.read_text().strip() == current for p in TARGET.glob(".aida-sources-*.sha256")):
        return 0
    print(f"source_stamp: the kernel's sources differ from those of the last '{name}' build "
          f"({'none stamped' if found is None else 'stamp ' + found[:12]}); cleaning its build products")
    env = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + os.pathsep + os.environ.get("PATH", ""))
    pkgs = [a for p in PACKAGES for a in ("-p", p)]
    for profile in ([], ["--release"]):
        subprocess.run(["cargo", "clean", "-q", *profile, *pkgs], cwd=KERNEL, env=env, check=True)
    shutil.rmtree(TARGET / "maturin", ignore_errors=True)
    for old in TARGET.glob(".aida-sources-*.sha256"):
        old.unlink()
    return 0


if __name__ == "__main__":
    sys.exit(main())
