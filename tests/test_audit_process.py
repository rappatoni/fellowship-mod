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
