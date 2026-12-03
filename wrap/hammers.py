"""Hammers for `hammer ISSUE with REASONER presuming F1, F2.`
(tasks.org, aida-tweety-hammer-hook).

A hammer constructs arguments for an issue from the document's
declarations with an external reasoner.  Hammers live in separate packages
and register under the ``acdc.hammers`` entry-point group, keyed by the
reasoner's name, e.g. in the package's ``pyproject.toml``::

    [project.entry-points."acdc.hammers"]
    aspic = "tweety_aida.hammer:hammer"

The registered callable takes ``(declarations, presumables, issue)``:

- ``declarations``: ``{name: (kind, text)}`` for every declaration of the
  document, ``kind`` as Fellowship reports it (``sort``, ``prop``,
  ``moxia``);
- ``presumables``: the formulas over the signature that may be presumed
  (besides every atomic proof and refutation, which a hammer may presume
  by itself: assertion by success, negation by failure);
- ``issue``: the proposition to argue about.

It returns an object with ``registrations`` (``(name, conclusion, proof
term)`` for `register`), ``debates`` (``(name, onus, issue, moves)`` with
moves ``(argument, verb, target, comment)``), ``notes`` (what it left out)
and ``text`` (the same as a document fragment).  A hammer refuses an
input it cannot use by raising ``ValueError``.
"""
from __future__ import annotations

from importlib.metadata import entry_points
from typing import Callable

GROUP = "acdc.hammers"

#: Packages that provide hammers, for the "not installed" hint.
KNOWN_PACKAGES = {"aspic": "tweety-aida"}


class HammerNotFound(LookupError):
    """No hammer is installed for the requested reasoner."""


def available_hammers() -> list[str]:
    return sorted({ep.name for ep in entry_points(group=GROUP)})


def load_hammer(reasoner: str) -> Callable:
    for ep in entry_points(group=GROUP, name=reasoner):
        return ep.load()
    raise HammerNotFound(reasoner)


def missing_hammer_message(reasoner: str) -> str:
    available = ", ".join(available_hammers()) or "none"
    message = f"no hammer for reasoner '{reasoner}' is installed (available: {available})"
    package = KNOWN_PACKAGES.get(reasoner)
    if package:
        message += f"; install the {package} package"
    return message
