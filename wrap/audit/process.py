"""Run a foreground verifier in its own process group."""
import os
import signal
import subprocess
from contextlib import suppress


def run(cmd, cwd=None, env=None, timeout=120):
    try:
        with subprocess.Popen(cmd, cwd=cwd, env=env, start_new_session=True, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True) as proc:
            try:
                stdout, stderr = proc.communicate(timeout=timeout)
            except subprocess.TimeoutExpired:
                return None, "timeout"
            finally:
                # The leader can exit before a child, including on an internal solver timeout.
                with suppress(ProcessLookupError):
                    os.killpg(proc.pid, signal.SIGKILL)
            return proc.returncode, stdout + stderr
    except OSError as exc:
        return None, f"{type(exc).__name__}: {exc}"
