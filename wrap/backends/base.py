"""The exceptions a backend raises; wrap/prover.py re-exports them."""


class ProverError(Exception):
    """A refusal.  ``ui`` is Fellowship's human-facing reply, without the
    machine block, when Fellowship gave one ("" otherwise)."""

    def __init__(self, *args, ui: str = ""):
        super().__init__(*args)
        self.ui = ui


class MachinePayloadError(ProverError):
    pass
