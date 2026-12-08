"""A command slower than ACDC_TIMEOUT is waited for, not abandoned
(tasks.org, aida-prover-timeout-desync): giving up left the late reply in
the pipe, where the next command read it as its own answer."""
import pytest

from wrap.cli import setup_prover

pytestmark = pytest.mark.fellowship   # Fellowship's process and its transport
from wrap.prover import ProverError


@pytest.fixture
def slow_prover(monkeypatch):
    def make(timeout, grace):
        monkeypatch.setenv("ACDC_TIMEOUT", str(timeout))
        monkeypatch.setenv("ACDC_GRACE", str(grace))
        return setup_prover()
    made = []
    yield lambda t, g: made.append(make(t, g)) or made[-1]
    for p in made:
        try:
            p.close()
        except Exception:
            pass


def test_a_reply_after_the_timeout_is_still_the_commands_own(slow_prover, caplog):
    p = slow_prover(0.001, 30)
    p.send_command("declare A, B : bool.")
    state = p.send_command("theorem t : (A -> A).", include_ui=True)
    assert state.get("goals")
    p.send_command("elim a.")
    p.send_command("axiom a.")
    p.send_command("discard theorem.")
    # every reply belonged to its command: a fresh theorem starts cleanly
    state = p.send_command("theorem u : (B -> B).", include_ui=True)
    assert "B" in str(state.get("goals"))
    p.send_command("discard theorem.")


def test_no_reply_even_after_the_grace_period_loses_the_session(slow_prover):
    p = slow_prover(0.2, 0.2)
    p.send_command("declare A : bool.")
    with pytest.raises(ProverError, match="session is lost"):
        p.send_command("theorem t : (A")            # Fellowship waits for the rest
    with pytest.raises(ProverError, match="session is lost"):
        p.send_command("declare B : bool.")         # refused, not answered out of step


def test_a_dead_prover_loses_the_session(slow_prover):
    p = slow_prover(5, 5)
    p.send_command("declare A : bool.")
    p.prover.proc.kill()
    p.prover.proc.wait()
    with pytest.raises(ProverError, match="session is lost"):
        p.send_command("declare B : bool.")     # not a raw BrokenPipeError
    with pytest.raises(ProverError, match="session is lost"):
        p.send_command("declare C : bool.")
