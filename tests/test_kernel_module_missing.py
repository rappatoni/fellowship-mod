"""Without the kernel's module the default route says what to build (G7 condition 4).
AI-written (Claude Opus 5.5)."""
import sys

import pytest


def test_the_kernel_backend_names_what_to_build(monkeypatch):
    from wrap.backends.kernel import KernelBackend
    monkeypatch.setitem(sys.modules, "aida_kernel", None)        # import aida_kernel fails
    with pytest.raises(ModuleNotFoundError) as e:
        KernelBackend()
    assert "make kernel" in str(e.value) and "--backend fellowship" in str(e.value)


def test_acdc_exits_with_the_message(monkeypatch, tmp_path):
    from wrap import cli
    monkeypatch.setitem(sys.modules, "aida_kernel", None)
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    monkeypatch.setattr(sys, "argv", ["acdc", "--script", str(tmp_path / "none.fspy")])
    with pytest.raises(SystemExit) as e:
        cli.main()
    assert "make kernel" in str(e.value.code) and "--backend fellowship" in str(e.value.code)
