"""The kernel's certificates as a kind of result of the background audit (kernel/PLAN.md §7 and
plan items 26, 33; M8).

AI-written (Claude Opus 5.5 and Codex), 2026-12-08.  The kernel decides alone once it is the default; the
audit checks a sample of its decisions again with three independent tools.  Every result of the
engine's completed qed, the wrapper's direct type check and the environment's check and add_theorem is eligible: its
certificate (SPEC E.1) is submitted as the kind ``kernel`` when the kernel accepted it, 1 in 50
by default, and ``kernel_refused`` when it refused it, 1 in 200 (``ACDC_AUDIT_RATE_KERNEL``,
``ACDC_AUDIT_RATE_KERNEL_REFUSED``).  The key is the certificate itself, so a certificate is
audited at most once and the choice is reproducible.

Both kinds first replay the original term through the wrapper, checking the reconstructed shape.
What Fellowship reads is the certificate written for it (``for_fellowship``, P37 condition 2): one
quantifier per name (D-02) and, for an accepted certificate, every leaf literal, a difference in
bound names (D-01) spelled out by the quantifier and implication rules, so that Fellowship and Rocq
check such terms too.  Where a difference lies below a conjunction, disjunction or subtraction it
cannot be spelled out: the Fellowship check and Rocq are logged "not checked by Fellowship: bound
names (D-01) ..." (inconclusive), the closing and Vampire still run.
An accepted certificate (``check_accepted``):
1. *closing* (``aida_kernel.close_certificate``, close.rs): sites become axioms of their sequents,
   denials axioms of their negation, referents constants, a refutation of P a proof of
   P -> false; the kernel must accept the closed certificate strict, else "closing failed"
   (inconclusive).  A minimal-logic certificate whose closing needs ex falso is closed in full
   logic, a weaker check, and the log says so (plan item 26 c);
2. *Fellowship*: the pinned reference ``fsp`` (``kernel/reference-fsp.sha256``) replays the
   closed term step by step (``aida_kernel.fellowship_script``) in compile mode; it must define
   the theorem, else the outcome diverges ("Fellowship refuses the closed term");
3. *Rocq*: the same run exports the term (``checkout proof term coq.``) and ``rocq compile``
   checks it.  Whether a certificate is outside what the export supports is decided from the
   certificate beforehand, by the rule ``rocq_unsupported`` (plan item 26 a), and logged "not
   checked by Rocq"; a refusal by Rocq is never filed as "not supported" afterwards: it diverges
   ("Rocq refuses the export: export or Fellowship suspect");
4. *Vampire*: the closed statement as a TPTP problem (``aida_kernel.tptp_problem``).  When the
   axioms alone are contradictory the problem is restricted to the axioms the closed term names
   (plan item 26 b); if those contradict too, Vampire gives no information.  ``Theorem``
   confirms - a necessary condition only, since TFF sorts are non-empty and lj and minimal logic
   are checked classically (plan item 26 d) -, ``CounterSatisfiable`` diverges, anything else is
   inconclusive; a problem that is not first-order is skipped.

A refused certificate goes only through the original replay. Acceptance by Fellowship diverges.

A tool that is missing, times out or fails makes its part inconclusive and is logged; nothing is
fatal.  The cost is bounded (the author's decision at G7, condition 2): each tool runs for at most
``ACDC_AUDIT_TIMEOUT`` seconds (300 by default) and in at most ``ACDC_AUDIT_MEMORY_MB`` of resident
memory for its whole process group (a tenth of the machine's by default; ``wrap/audit/process.py``),
and the Fellowship check (the original replay, and the closed term's, which writes the Rocq file)
takes on a certificate of at most ``ACDC_AUDIT_MAX_NODES`` nodes (30,000 by default; the term's
nodes as the reader reads them, ``aida_kernel.term_size``).  Past a bound the part is logged
"not checked: too large" or "timeout" - inconclusive, never an alarm.  The public body (what may go to a public issue, plan item 33) holds the kind, each part's
verdict, the tools' versions, the logic and the SHA-256 of the certificate - no statement, name
or term; the certificate and every tool's input and output stay in the local report.
"""

from __future__ import annotations

import hashlib
import importlib.util
import logging
import os
import re
import shutil
import sys
import tempfile
from pathlib import Path

from wrap.audit.process import run as _run

ACCEPTED, REFUSED = "kernel", "kernel_refused"
RATES = {ACCEPTED: 50, REFUSED: 200}

#: The largest term the Fellowship check takes on, in nodes (``ACDC_AUDIT_MAX_NODES``).
MAX_NODES = 30_000


def too_large(certificate: str):
    """Why the Fellowship check does not take the certificate on, or None."""
    import aida_kernel
    bound = int(os.environ.get("ACDC_AUDIT_MAX_NODES") or MAX_NODES)
    try:
        nodes = aida_kernel.term_size(certificate)
    except ValueError:
        return None                       # an unreadable term is the checks' own business
    if nodes > bound:
        return f"too large: {nodes} nodes, past the bound of {bound} for the Fellowship check"
    return None

_ROOT = Path(__file__).resolve().parents[2]
logger = logging.getLogger(__name__)


# -- submission ------------------------------------------------------------------------------

def verdict_of(certificate: str) -> str:
    return next((ln[8:].strip() for ln in certificate.splitlines() if ln.startswith("verdict ")), "")


def submit_certificate(certificate: str, source: str):
    """Submit a certificate with its verdict line to the audit (never raises)."""
    try:
        from wrap import audit
        if not certificate or not audit.enabled():
            return None
        kind = ACCEPTED if verdict_of(certificate).startswith("accepted") else REFUSED
        return audit.submit(kind, {"certificate": certificate, "source": source}, certificate)
    except Exception:
        logger.debug("kernel audit submission failed", exc_info=True)
        return None


def submit_env(env, input_parts, verdict, sites, source):
    """Called from both Python Env methods with the environment before registration."""
    statement, term, origin = input_parts
    statement = " ".join(statement.splitlines()).strip()
    term = " ".join(term.splitlines()).strip()
    side = "refutation" if statement.lstrip().startswith("antitheorem") else "proof"
    lines = ["aida-certificate 1", f"id {source}", f"logic {env.logic} {'minimal' if env.minimal else 'full'}",
             *env.commands(), f"statement {statement}", f"side {side}", f"term-origin {origin}",
             f"term {term}", f"verdict {verdict}", *(f"site {site}" for site in sites)]
    return submit_certificate("\n".join(lines) + "\n", source)


def submit_from_engine(session) -> None:
    """Submit the engine’s completed qed check and its verdict (``KernelBackend``)."""
    try:
        from wrap import audit
        if audit.enabled():
            submit_certificate(session.certificate() or "", "engine qed")
    except Exception:
        logger.debug("could not submit the qed certificate", exc_info=True)


# -- the rule of plan item 26 (a) --------------------------------------------------------------

def rocq_unsupported(certificate: str):
    """Why the Rocq export does not support a certificate, decided from the certificate alone
    (plan item 26 a), or None.  The rule: the affine name ``_`` declared as a symbol (D-06); a
    declared constant used as the sort of another declaration (D-05); a declared axiom's or
    denial's name also declared as a symbol or bound as a first-order variable in the term (D-17: the export prints binder
    and leaf in one namespace)."""
    symbols, sort_names, sorts_used, axioms = set(), {"bool", "type"}, set(), set()
    for line in certificate.splitlines():
        decl = re.fullmatch(r"(declare|deny)\s+([^:]+):\s*(.*?)\.\s*", line)
        if not decl:
            continue
        verb, left, right = decl.groups()
        names = {name.strip() for name in left.split(",")}
        if verb == "deny" or right.startswith("("):
            axioms.update(names)
        else:
            symbols.update(names)
            if right == "type":
                sort_names.update(names)
            sorts_used.update(re.findall(r"[\w']+", right))
    if "_" in symbols:
        return "the affine name _ declared as a symbol (D-06)"
    if (symbols - sort_names) & sorts_used:
        return "a declared constant used as a sort (D-05)"
    term = next((ln[5:] for ln in certificate.splitlines() if ln.startswith("term ")), "")
    # Universal introduction and existential elimination bind first-order variables.
    # A mu continuation or a lambda over a proposition has a different category.
    first_order_binders = {name for name, sort in re.findall(
        r"(?:\\|\()([\w']+):([\w']+)\)?\.", term) if sort in sort_names}
    if axioms & (symbols | first_order_binders):
        return "an axiom's name also a symbol or a first-order binder (D-17)"
    return None


# -- tools -----------------------------------------------------------------------------------

def reference_fsp():
    """The pinned Fellowship (path, SHA-256), or (None, why)."""
    try:
        spec = importlib.util.spec_from_file_location("aida_reference", _ROOT / "kernel/tools/reference.py")
        reference = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(reference)
        fsp, digest, _ = reference.resolve()
        return str(fsp), digest
    except (OSError, ImportError, ValueError, SystemExit) as e:
        return None, f"{type(e).__name__}: {e}"


def tool_versions() -> dict:
    import aida_kernel
    # Wheels of deliberately wrong kernels can carry the same package version.
    module = next(Path(aida_kernel.__file__).parent.glob("aida_kernel*.so"), None)
    out = {"kernel": hashlib.sha256(module.read_bytes()).hexdigest() if module else "unavailable"}
    fsp, digest = reference_fsp()
    out["fellowship"] = digest if fsp else "unavailable"
    for name, args in (("rocq", ["rocq", "--version"]), ("vampire", ["vampire", "--version"])):
        if shutil.which(name) is None:
            out[name] = "missing"
            continue
        _, text = _run(args, timeout=30)
        out[name] = (text or "").strip().splitlines()[0][:120] if text else "unknown"
    return out


def szs(output: str) -> str:
    m = re.search(r"SZS status (\w+)", output or "")
    return m.group(1) if m and m.group(1) in {"Unsatisfiable", "Satisfiable", "Theorem", "CounterSatisfiable",
                                             "Timeout", "GaveUp", "Unknown", "ResourceOut"} else "no status"


def restrict_to_term(problem: str, closed: str) -> str:
    """The TPTP problem with only the axioms the closed term names (plan item 26 b)."""
    term = next((ln[5:] for ln in closed.splitlines() if ln.startswith("term ")), "")
    names = {re.sub(r"[^a-zA-Z0-9]", "_", n) for n in re.findall(r"[A-Za-z_][\w']*", term)}
    kept = []
    for ln in problem.splitlines():
        m = re.match(r"tff\((?:ax|den)_(\w+), axiom,", ln)
        if m is None or m.group(1) in names:
            kept.append(ln)
    return "\n".join(kept) + "\n"


def _statement_name(certificate: str):
    m = re.search(r"(?m)^statement (?:anti)?theorem (\S+?)\s*:", certificate)
    return m.group(1) if m else None


def fellowship_replay(script: str, name: str, work: Path, export: bool, timeout: float):
    """Run the pinned Fellowship on a script in compile mode: (defined, output, exported .v or
    None), or (None, why, None) when Fellowship is not available."""
    fsp, digest = reference_fsp()
    if fsp is None:
        return None, f"Fellowship not available: {digest}", None
    path = work / "replay.fsp"
    path.write_text(script + ("checkout proof term coq.\n" if export else ""))
    env = dict(os.environ, FSP_MACHINE="0", FSP_EXPORT_BATCH="1")
    v = work / "replay.v"
    v.unlink(missing_ok=True)
    code, out = _run([fsp, "-ascii", "-o", str(work / "replay"), "-c", path.name], cwd=work, env=env,
                     timeout=timeout)
    if code is None or code < 0:
        return None, out or "Fellowship ended abnormally", None
    defined = bool(name) and re.search(rf"\b{re.escape(name)} defined\b", out or "") is not None
    if not defined and (code != 0 and not re.search(r"(?m)^\s*> ", out)):
        return None, out or "Fellowship failed before reporting a verdict", None
    return defined, out, (v if v.exists() else None)


# -- the checks ------------------------------------------------------------------------------

def _public(kind: str, certificate: str, parts: dict, versions: dict) -> str:
    logic = next((ln[6:] for ln in certificate.splitlines() if ln.startswith("logic ")), "?")
    if logic not in ("lj full", "lj minimal", "lk full", "lk minimal"):
        logic = "unknown"
    lines = [f"kind: {kind}", f"certificate sha256: {hashlib.sha256(certificate.encode()).hexdigest()}",
             f"logic: {logic}"]
    lines += [f"{part}: {verdict}" for part, verdict in parts.items()]
    lines += [f"{tool}: {version}" for tool, version in versions.items()]
    return "\n".join(lines) + "\n"


def _outcome(kind, certificate, parts, files, diverging, inconclusive, versions):
    from wrap.audit.checks import Outcome
    if diverging:
        verdict, summary = "diverge", "; ".join(diverging)
    elif inconclusive:
        verdict, summary = "inconclusive", "; ".join(inconclusive)
    else:
        verdict, summary = "agree", "; ".join(f"{p}: {v}" for p, v in parts.items())
    return Outcome(verdict, summary, details={"parts": parts, "versions": versions}, files=files,
                   public_body=_public(kind, certificate, parts, versions))


def original_replay(certificate, work, timeout, parts, files, diverging, inconclusive, accepted, registration=False):
    fsp, _ = reference_fsp()
    if not fsp:
        parts["original"] = "Fellowship unavailable"
        inconclusive.append("Fellowship unavailable")
        return
    path = work / "original.cert"
    path.write_text(certificate)
    env = dict(os.environ, ACDC_BACKEND="fellowship", ACDC_TYPECHECK_ROUTE="replay", ACDC_PARSER="lark",
               ACDC_FSP=fsp, ACDC_AUDIT="off", ACDC_AUDIT_ISSUES="off")
    args = [sys.executable, "-m", "wrap.audit.fellowship_leg", str(path)]
    if registration:
        args.append("--registration")
    code, out = _run(args, cwd=_ROOT,
                     env=env, timeout=timeout)
    files["original-replay.out"] = out
    if code is None:
        parts["original"] = f"inconclusive ({out})"
        inconclusive.append(f"original Fellowship replay: {out}")
    elif code not in (0, 10):
        parts["original"] = "inconclusive"
        inconclusive.append("original Fellowship replay unavailable or incomplete")
    else:
        parts["original"] = "accepted" if code == 0 else "refused"
        if (code == 0) != accepted:
            diverging.append("Fellowship refuses the original term" if accepted else
                             "Fellowship accepts what the kernel refused")


def for_fellowship(certificate: str, files: dict):
    """The certificate as Fellowship is to read it (``aida_kernel.fellowship_certificate``, P37
    condition 2): one quantifier per name (D-02) and, when accepted, every leaf literal, a
    difference in bound names (D-01) spelled out by the quantifier and implication rules.
    ``(text, None)``, or ``(None, why)`` when a difference in bound names cannot be spelled out
    (``UNEXPANDABLE``), or ``(certificate, None)`` when it cannot be written for another reason
    (the checks then take the original as before)."""
    import aida_kernel
    try:
        sent = aida_kernel.fellowship_certificate(certificate)
    except ValueError as e:
        if str(e).startswith(UNEXPANDABLE_PREFIX):
            return None, str(e)
        files["for-fellowship.txt"] = str(e)
        return certificate, None
    files["for-fellowship.cert"] = sent
    return sent, None


#: The start of aida_elab::literal::UNEXPANDABLE.
UNEXPANDABLE_PREFIX = "not checked by Fellowship: bound names (D-01)"


def check_accepted(payload: dict, timeout: float):
    import aida_kernel
    certificate = payload["certificate"]
    versions = tool_versions()
    parts, files, diverging, inconclusive = {}, {"certificate.cert": certificate}, [], []
    with tempfile.TemporaryDirectory(prefix="acdc-audit-kernel-") as tmp:
        work = Path(tmp)
        sent, unexpandable = for_fellowship(certificate, files)
        large = unexpandable or too_large(sent)
        if large:
            parts["original"] = large if unexpandable else f"not checked: {large}"
            inconclusive.append(large)
        else:
            original_replay(sent, work, timeout, parts, files, diverging, inconclusive, True)
        try:
            closed = aida_kernel.close_certificate(sent or certificate)
            report = aida_kernel.check_certificate(closed)
            if "accepted strict" not in report:
                raise ValueError(report)
        except (ValueError, RuntimeError) as e:
            parts["closing"] = "failed"
            files["closing.txt"] = str(e)
            return _outcome(ACCEPTED, certificate, parts, files, diverging, inconclusive + ["closing failed"], versions)
        files["closed.cert"] = closed
        parts["closing"] = ("ok, closed in full logic (a weaker check)" if "# closed in full logic" in closed
                            else "ok")
        unsupported = rocq_unsupported(certificate)
        script = None
        if large:
            parts["fellowship"] = large if unexpandable else f"not checked: {large}"
            parts["rocq"] = (f"not checked by Rocq: {unsupported}" if unsupported
                             else "not run (the Fellowship check writes its file)")
        else:
            try:
                script = aida_kernel.fellowship_script(closed)
            except ValueError as e:
                parts["fellowship"] = "no steps"
                inconclusive.append(f"no steps for the closed term ({e})")
        if script is not None:
            files["replay.fsp"] = script
            defined, out, v = fellowship_replay(script, _statement_name(closed), work, unsupported is None, timeout)
            files["fellowship.out"] = out or ""
            if defined is None:
                parts["fellowship"] = "not run"
                inconclusive.append(out)
            elif not defined:
                parts["fellowship"] = "refuses the closed term"
                diverging.append("Fellowship refuses the closed term")
            else:
                parts["fellowship"] = "confirmed"
            # Rocq
            if unsupported:
                parts["rocq"] = f"not checked by Rocq: {unsupported}"
            elif defined is not True:
                parts["rocq"] = "not run"
            elif shutil.which("rocq") is None:
                parts["rocq"] = "rocq missing"
                inconclusive.append("rocq missing")
            elif v is None:
                parts["rocq"] = "no file exported"
                inconclusive.append("Fellowship accepted the closed term but exported no file")
            else:
                files["replay.v"] = v.read_text()
                code, out = _run(["rocq", "compile", v.name], cwd=work, timeout=timeout)
                files["rocq.out"] = out or ""
                if code == 0:
                    parts["rocq"] = "confirmed"
                elif code is None or code < 0:
                    parts["rocq"] = "interrupted"
                    inconclusive.append(f"Rocq did not complete ({out})" if code is None
                                        else "Rocq did not complete")
                else:
                    parts["rocq"] = "refuses the export"
                    diverging.append("Rocq refuses the export: export or Fellowship suspect")
        # Vampire
        try:
            problem = aida_kernel.tptp_problem(closed)
            axioms = aida_kernel.tptp_problem(closed, axioms_only=True)
        except ValueError as e:
            parts["vampire"] = "not first-order: skipped" if "not first-order" in str(e) else "no problem written"
            if "not first-order" not in str(e):
                inconclusive.append(f"no TPTP problem ({e})")
            problem = None
        if problem is not None:
            if shutil.which("vampire") is None:
                parts["vampire"] = "vampire missing"
                inconclusive.append("vampire missing")
            else:
                seconds = max(5, int(min(timeout, 300) // 3))
                files["problem.p"], files["axioms.p"] = problem, axioms

                def vampire(text, name):
                    (work / name).write_text(text)
                    code, out = _run(["vampire", "--mode", "casc", "-t", str(seconds), name], cwd=work,
                                     timeout=seconds + 30)
                    files[name + ".out"] = out or ""
                    return out if code is None else szs(out)       # a bound reached: its reason

                restricted = ""
                axiom_status = vampire(axioms, "axioms.p")
                if axiom_status == "Unsatisfiable":
                    problem = restrict_to_term(problem, closed)
                    files["restricted.p"] = problem
                    restricted = " (restricted to the axioms the term names)"
                    restricted_status = vampire(restrict_to_term(axioms, closed), "restricted_axioms.p")
                    if restricted_status == "Unsatisfiable":
                        parts["vampire"] = "no information: the axioms the term names contradict"
                        inconclusive.append("the restricted axioms contradict")
                        problem = None
                    elif restricted_status != "Satisfiable":
                        parts["vampire"] = "inconclusive (restricted axioms)"
                        inconclusive.append("Vampire did not settle the restricted axioms")
                        problem = None
                elif axiom_status != "Satisfiable":
                    parts["vampire"] = "inconclusive (axiom consistency)"
                    inconclusive.append("Vampire did not settle the consistency of the axioms")
                    problem = None
                if problem is not None:
                    status = vampire(problem, "conjecture.p")
                    if status == "Theorem":
                        parts["vampire"] = f"confirmed{restricted} (a necessary condition only)"
                    elif status == "CounterSatisfiable":
                        parts["vampire"] = f"counter-model{restricted}"
                        diverging.append("Vampire finds a counter-model")
                    else:
                        parts["vampire"] = f"inconclusive ({status}){restricted}"
                        inconclusive.append("Vampire returned no verdict")
    return _outcome(ACCEPTED, certificate, parts, files, diverging, inconclusive, versions)


def check_refused(payload: dict, timeout: float):
    certificate = payload["certificate"]
    versions = tool_versions()
    parts, files, diverging, inconclusive = {}, {"certificate.cert": certificate}, [], []
    sent, _ = for_fellowship(certificate, files)      # a refused term is printed only (D-02)
    sent = sent or certificate
    large = too_large(sent)
    if large:
        parts["original"] = parts["fellowship"] = f"not checked: {large}"
        inconclusive.append(large)
        return _outcome(REFUSED, certificate, parts, files, diverging, inconclusive, versions)
    with tempfile.TemporaryDirectory(prefix="acdc-audit-kernel-") as tmp:
        original_replay(sent, Path(tmp), timeout, parts, files, diverging, inconclusive, False,
                        registration=payload.get("source") == "env.add_theorem")
        parts["fellowship"] = {"accepted": "accepts the term", "refused": "refuses the term"}.get(
            parts["original"], "not run")
    return _outcome(REFUSED, certificate, parts, files, diverging, inconclusive, versions)


def _register():
    from wrap.audit.checks import register
    register(ACCEPTED, check_accepted, rate=RATES[ACCEPTED])
    register(REFUSED, check_refused, rate=RATES[REFUSED])


_register()
