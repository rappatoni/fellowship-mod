"""Tool timeouts include children still running after their parent exits."""
import fcntl
import os
import signal
import sys
import time

from wrap.audit.process import run


def test_timeout_stops_orphan_holding_output_pipe(tmp_path):
    lock = tmp_path / "child.lock"
    child = """
import fcntl, os, sys, time
with open(sys.argv[1], 'w') as f:
    fcntl.flock(f, fcntl.LOCK_EX)
    f.write(str(os.getpid()))
    f.flush()
    time.sleep(30)
"""
    parent = "import subprocess, sys; subprocess.Popen([sys.executable, '-c', sys.argv[1], sys.argv[2]])"
    started = time.monotonic()
    try:
        assert run([sys.executable, "-c", parent, child, str(lock)], timeout=1) == (None, "timeout")
        assert time.monotonic() - started < 5
        with lock.open() as handle:
            deadline = time.monotonic() + 3
            while True:
                try:
                    fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    break
                except BlockingIOError:
                    if time.monotonic() >= deadline:
                        raise AssertionError("timed-out descendant still holds its lock") from None
                    time.sleep(.02)
    finally:
        if lock.exists():
            with lock.open() as handle:
                try:
                    fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
                except BlockingIOError:
                    os.kill(int(handle.read()), signal.SIGKILL)


def test_memory_bound_stops_the_whole_group():
    """A tool's process group past the memory bound is ended and reported (G7 condition 2): here
    a grandchild holds 300 MB while its parent sleeps."""
    # random bytes: macOS compresses a page of one repeated byte, which then is not resident
    child = "import os, time; b = os.urandom(300 * 2**20); time.sleep(30)"
    parent = ("import subprocess, sys, time; subprocess.Popen([sys.executable, '-c', sys.argv[1]]); "
              "time.sleep(30)")
    started = time.monotonic()
    code, why = run([sys.executable, "-c", parent, child], timeout=60, memory_mb=100)
    assert code is None and why.startswith("too large: past the memory bound of 100 MB"), why
    assert time.monotonic() - started < 20


def test_the_memory_bound_is_a_tenth_of_the_machine_by_default(monkeypatch):
    from wrap.audit import process
    monkeypatch.delenv("ACDC_AUDIT_MEMORY_MB", raising=False)
    assert process.memory_bound_mb() == max(64, process.machine_memory_mb() // 10)
    monkeypatch.setenv("ACDC_AUDIT_MEMORY_MB", "123")
    assert process.memory_bound_mb() == 123


def test_a_group_that_cannot_be_signalled_keeps_the_tools_result(monkeypatch):
    """macOS refuses killpg with EPERM on a group of zombies; the tool's result stands (P37
    conditions: a suite run on the Mini lost a Fellowship verdict so)."""
    import os

    from wrap.audit import process

    def refuse(pgid, sig):
        raise PermissionError(1, "Operation not permitted")

    monkeypatch.setattr(os, "killpg", refuse)
    assert process.run(["echo", "done"], timeout=10) == (0, "done\n")
