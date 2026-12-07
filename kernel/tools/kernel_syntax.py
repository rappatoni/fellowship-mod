"""Moved to ``core/ac/kernel_syntax.py`` (M5: the direct type check uses it); kept here for the
kernel's tools."""
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from core.ac.kernel_syntax import *  # noqa: E402,F401,F403
from core.ac.kernel_syntax import ends_in_destruct, formulas_of, kernel_text  # noqa: E402,F401
