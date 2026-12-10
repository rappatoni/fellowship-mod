"""Replay the original certificate with the wrapper's instruction and shape checks (PLAN §7)."""
import re
import sys
from contextlib import contextmanager
from pathlib import Path


@contextmanager
def replay_input(certificate: str):
    import aida_kernel

    from core.ac.ast import Deleg, Geled, Goal, Laog, ProofTerm
    from core.ac.resolve import resolve
    from core.ac.syntax import parse_proof_term
    from core.dc.argument import Argument
    from wrap.cli import setup_prover

    lines = certificate.splitlines()
    def field(name):
        return next(line[len(name) + 1:] for line in lines if line.startswith(name + " "))
    statement = re.fullmatch(r"(anti)?theorem\s+([^\s:]+)\s*:\s*(?:\[([^]]*)\]\s*)?(.+?)\s*\.", field("statement"))
    if not statement:
        raise ValueError("unreadable statement")
    anti, name, refs, prop = statement.groups()
    logic, strength = field("logic").split()
    if logic not in ("lk", "lj") or strength not in ("minimal", "full"):
        raise ValueError("unknown logic")
    prover = setup_prover()
    try:
        prover.new_document(logic, strength == "minimal")
        for line in lines:
            if line.startswith(("declare ", "deny ")):
                result = prover.send_command(line)
                if result.get("errors") or not any("defined" in note for note in result.get("notes", [])):
                    raise ValueError("reference refused a declaration")
        text = aida_kernel.fellowship_term(field("term"), bool(anti))
        term = resolve(parse_proof_term(Argument._normalize_pt_to_unicode(text),
                                       category="context" if anti else "term"), prover.declarations)
        sites = [line[5:] for line in lines if line.startswith("site ")]
        props = {line.split()[0]: line.rpartition(" ; ")[2] for line in sites}
        stack = [term]
        while stack:
            node = stack.pop()
            if isinstance(node, (Goal, Laog, Deleg, Geled)):
                node.prop = props.get(str(node.number))
            else:
                stack.extend(c for c in (getattr(node, "term", None), getattr(node, "context", None))
                             if isinstance(c, ProofTerm))
        yield (prover, term, name, prop, bool(anti), refs), sites, field("verdict").startswith("accepted")
    finally:
        prover.close()


def replay(certificate, registration=False):
    from core.dc.typecheck import (
        TypeCheckFailed,
        _typecheck_replay,
        site_difference,
        term_sites,
    )

    with replay_input(certificate) as (args, sites, accepted):
        try:
            rebuilt = _typecheck_replay(*args)
        except TypeCheckFailed as exc:
            if args[0].lost:
                raise RuntimeError(args[0].lost) from exc
            print(exc)
            return 10
        if registration and (term_sites(rebuilt) or args[-1] or "?" in args[3]):
            print("Fellowship requires a closed proof without discourse referents for registration")
            return 10
        if accepted:
            difference = site_difference(rebuilt, sites)
            if difference:
                print(difference)
                return 10
        return 0


if __name__ == "__main__":
    try:
        result = replay(Path(sys.argv[1]).read_text(), "--registration" in sys.argv[2:])
    except Exception as exc:  # noqa: BLE001 -- child-process infrastructure failures are inconclusive
        print(f"{type(exc).__name__}: {exc}")
        result = 2
    sys.exit(result)
