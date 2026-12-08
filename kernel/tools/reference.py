#!/usr/bin/env python3
"""The reference Fellowship of the kernel rewrite (gate G0, condition 4).

    kernel/tools/reference.py [--fsp PATH]      # check and print it

Every tool of kernel/tools/ runs this checkout's ``wrap/fellowship/fsp``,
whatever ACDC_FSP says (``~/.zshenv`` may point it at another checkout),
and refuses to run if that binary's SHA-256 is not pinned in
``kernel/reference-fsp.sha256``.  ``--fsp PATH`` runs another binary on
purpose: it is then reported as not pinned.  Each tool prints the hash it
ran with, and which pinned build it is, in its report.

The pin file has one line per build, ``SHA256  wrap/fellowship/fsp``,
each after a comment line that labels it.  The first is the reference.  A
further line is a build of the same sources for another machine (decided by
the author 2026-12-06: the Mac Mini, macOS 26.1, cannot run the macOS 27
build), pinned only after the corpus recorded with the reference replayed
on it without a difference; its label names that replay.

Until M4 the reference was gate G0's build (fd2f50b4..., Mac Mini 0e4c7aa2...).
M4 added the three Rocq printing fixes of plan item 12. M8 also includes the
existential-constructor hint and subtraction repairs of item 32(d).
The review packets record the earlier pins and their replay evidence.
"""
import argparse
import hashlib
import os
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FSP = ROOT / "wrap" / "fellowship" / "fsp"
PINNED_FILE = ROOT / "kernel" / "reference-fsp.sha256"


class NotTheReference(SystemExit):
    pass


def sha256(path: Path) -> str:
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def pins() -> dict:
    """{sha256: label} of every pinned build, the reference first; a
    build's label is the comment line before its hash line."""
    out, label = {}, None
    for line in PINNED_FILE.read_text().splitlines():
        if line.startswith("#"):
            label = line.lstrip("# ").strip()
        elif line.strip():
            out[line.split()[0]] = label or "reference"
            label = None
    return out


def pinned() -> str:
    """The reference (the first line)."""
    return next(iter(pins()))


def resolve(override=None) -> tuple[Path, str, bool]:
    """(path, its SHA-256, whether it is the pinned reference).  Raises
    NotTheReference when this checkout's binary is not the pinned one."""
    if override:
        path = Path(override).resolve()
        digest = sha256(path)
        return path, digest, digest in pins()
    digest = sha256(FSP)
    if digest not in pins():
        raise NotTheReference(
            f"{FSP} has SHA-256 {digest}, not a pinned build ({', '.join(pins())}; "
            f"{PINNED_FILE.relative_to(ROOT)}); rebuild it (make fsp) or pass --fsp on purpose")
    return FSP, digest, True


def describe(path: Path, digest: str, is_reference: bool) -> str:
    label = pins().get(digest)
    return f"fsp {path} SHA-256 {digest}" + (f" (pinned: {label})" if label else " (NOT pinned)")


def env_with(path: Path, base=None) -> dict:
    """An environment in which the wrapper resolves ``path`` (ACDC_FSP wins)."""
    env = dict(os.environ if base is None else base)
    env["ACDC_FSP"] = str(path)
    return env


def add_argument(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--fsp", metavar="PATH",
                        help="run this Fellowship binary instead of the pinned reference")


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    add_argument(ap)
    args = ap.parse_args()
    try:
        print(describe(*resolve(args.fsp)))
    except NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
