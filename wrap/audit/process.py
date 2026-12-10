"""Run a foreground verifier in its own process group, bounded in time and memory.

The time bound is the caller's (``ACDC_AUDIT_TIMEOUT``, 300 s by default, for each tool).  The
memory bound is the resident memory of the whole process group, sampled twice a second:
``ACDC_AUDIT_MEMORY_MB``, by default a tenth of the machine's memory (the author's decision at
G7, kernel/reviews/G7-review.md condition 2).  Past either bound the group is ended and the
caller gets ``(None, "timeout")`` or ``(None, "too large: …")``; the audit logs the part as
inconclusive, never as an alarm.
"""
import os
import signal
import subprocess
import time
from contextlib import suppress

#: How often the group's memory is sampled, in seconds.
SAMPLE = 0.5


def machine_memory_mb() -> int:
    try:
        return os.sysconf("SC_PAGE_SIZE") * os.sysconf("SC_PHYS_PAGES") // 2**20
    except (ValueError, OSError, AttributeError):
        out = subprocess.run(["sysctl", "-n", "hw.memsize"], capture_output=True, text=True).stdout
        return int(out.strip() or 0) // 2**20


def memory_bound_mb() -> int:
    """``ACDC_AUDIT_MEMORY_MB``, or a tenth of the machine's memory."""
    value = os.environ.get("ACDC_AUDIT_MEMORY_MB")
    if value:
        return int(value)
    return max(64, machine_memory_mb() // 10)


def group_memory_mb(pgid: int) -> float:
    """The resident memory of the processes of a process group, in MB."""
    out = subprocess.run(["ps", "-A", "-o", "pgid=,rss="], capture_output=True, text=True).stdout
    total = 0
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0] == str(pgid):
            total += int(parts[1])
    return total / 1024


def run(cmd, cwd=None, env=None, timeout=120, memory_mb=None):
    """``(returncode, output)``, or ``(None, reason)`` when the tool did not start
    (``ERROR: …``), ran past ``timeout`` seconds (``timeout``) or past ``memory_mb`` resident
    (default ``memory_bound_mb()``; ``too large: …``)."""
    bound = memory_bound_mb() if memory_mb is None else memory_mb
    try:
        with subprocess.Popen(cmd, cwd=cwd, env=env, start_new_session=True, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True) as proc:
            start = time.monotonic()
            try:
                while True:
                    left = timeout - (time.monotonic() - start)
                    if left <= 0:
                        return None, "timeout"
                    try:
                        stdout, stderr = proc.communicate(timeout=min(SAMPLE, left))
                        return proc.returncode, stdout + stderr
                    except subprocess.TimeoutExpired:
                        used = group_memory_mb(proc.pid)
                        if used > bound:
                            return None, (f"too large: past the memory bound of {bound} MB "
                                          f"({used:.0f} MB resident)")
            finally:
                # The leader can exit before a child, including on an internal solver timeout.
                # A group already gone is ProcessLookupError; macOS gives EPERM for a group of
                # zombies (seen under parallel tests on the Mini, P37 conditions): neither undoes
                # the result the tool gave.
                with suppress(ProcessLookupError, PermissionError):
                    os.killpg(proc.pid, signal.SIGKILL)
                with suppress(Exception):
                    proc.communicate(timeout=5)
    except OSError as exc:
        return None, f"{type(exc).__name__}: {exc}"
