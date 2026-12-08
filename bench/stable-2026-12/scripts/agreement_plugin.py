"""pytest plugin: at every stable call AIDA makes, compare BAss with adf-bdd.

AI-written (Claude Opus 5.5), 2026-12-08, for tasks.org aida-bass-stable.
Wraps ``core.comp.oracle.run_bass``: its answer is returned unchanged, and
for each distinct (ADF, mode) adf-bdd ``naive --stm`` is run as well; one
JSON line per distinct ADF goes to AGREEMENT_LOG (default
./bass-agreement.jsonl, one file per worker).

    PYTHONPATH=bench/stable-2026-12/scripts BASS_BIN=... \\
        .venv/bin/pytest -q -n auto -m "slow or not slow" -p agreement_plugin tests
"""
import hashlib
import json
import os
import time

LOG = os.environ.get("AGREEMENT_LOG", "bass-agreement.jsonl")
_seen = set()


def _as_set(interpretations):
    return sorted(sorted((k, v) for k, v in i.items()) for i in interpretations)


def pytest_configure(config):
    from core.comp import oracle
    import core.comp.adf_label as adf_label
    original = oracle.run_bass

    def wrapped(adf, mode="stable", binary=None, timeout=None):
        started = time.perf_counter()
        theirs, error = None, None
        try:
            ours = original(adf, mode, binary, timeout)
        except Exception as e:                      # the caller sees it as before
            ours, error = None, e
        t_bass = time.perf_counter() - started
        if mode == "stable" and adf.statements:
            text, _ = oracle.diamond_export(adf)
            key = hashlib.sha1(text.encode()).hexdigest()
            if key not in _seen:
                _seen.add(key)
                started = time.perf_counter()
                try:
                    theirs = oracle.run_adf_bdd(adf, "stable")
                    adf_error = None
                except Exception as e:
                    adf_error = f"{type(e).__name__}: {e}"
                t_adf = time.perf_counter() - started
                record = {
                    "hash": key[:12], "n": len(adf.statements),
                    "bass_s": round(t_bass, 4), "adf_bdd_s": round(t_adf, 4),
                    "bass_models": None if ours is None else len(ours),
                    "adf_bdd_models": None if theirs is None else len(theirs),
                    "agree": (None if ours is None or theirs is None
                              else _as_set(ours) == _as_set(theirs)),
                    "bass_error": None if error is None else f"{type(error).__name__}: {error}",
                    "adf_bdd_error": adf_error,
                    "test": os.environ.get("PYTEST_CURRENT_TEST"),
                }
                path = LOG if not os.environ.get("PYTEST_XDIST_WORKER") else \
                    LOG.replace(".jsonl", f".{os.environ['PYTEST_XDIST_WORKER']}.jsonl")
                with open(path, "a") as fh:
                    fh.write(json.dumps(record) + "\n")
        if error is not None:
            raise error
        return ours

    oracle.run_bass = wrapped
    if getattr(adf_label, "run_bass", None) is original:
        adf_label.run_bass = wrapped
