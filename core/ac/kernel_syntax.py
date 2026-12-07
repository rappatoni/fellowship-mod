"""The wrapper's proof terms in the kernel's text syntax (SPEC C.4).

(Moved here from ``kernel/tools/kernel_syntax.py`` for the direct type check, M5.)

The recorder keeps each term the wrapper sent twice, as the wrapper prints it
(``wrap/backends/record.py``, ``note_sent_term``): plain, with annotated
leaves and sites and commands ``<t||e>``, and verbose, the same with each
command's formula, ``<t|P|e>``.  The wrapper's grammar reads the plain form
only.  ``kernel_text`` prints a parsed term in Fellowship's ASCII printing
(SPEC C.3) with every command written ``<t:P:e>`` (``<t::e>`` where no
formula is known) and without annotations on leaves or sites, which the
kernel's text syntax does not have; the formulas are those of the verbose
form, in the order its separators come.

λ, ``*`` and pairs print alike in their propositional and first-order
readings, so nothing has to be resolved here.
"""
import re

from core.ac.ast import (
    DI,
    ID,
    Admal,
    Cons,
    ConsFO,
    Deleg,
    DestructTermsPairFO,
    Geled,
    Goal,
    Lamda,
    LamdaFO,
    Laog,
    Mu,
    Mutilde,
    Sonc,
    TermsPairFO,
)

_SEPARATOR = re.compile(r"\|([^|]*)\|")


class Unprintable(Exception):
    pass


def formulas_of(verbose: str) -> list:
    """The formula of each command of a verbose term, in text order (empty
    where the wrapper had none)."""
    return [m.group(1) for m in _SEPARATOR.finditer(verbose)]


def ends_in_destruct(n) -> bool:
    """A co-abstraction whose body ends in a first-order destructor."""
    while isinstance(n, Admal):
        n = n.context
    return isinstance(n, DestructTermsPairFO)


def kernel_text(node, formulas=()) -> str:
    """``node`` (core/ac/ast.py) in the kernel's syntax; ``formulas`` are
    the commands' formulas in text order, all of them or none."""
    queue = list(formulas)
    used = [0]

    def formula():
        used[0] += 1
        return queue[used[0] - 1] if used[0] <= len(queue) else ""

    def paren(text, wrap):
        return f"({text})" if wrap else text

    def go(n) -> str:
        if isinstance(n, Mu):
            term = go(n.term)
            sep = formula()
            return f";:{n.id.name}:{n.prop}.<{term}:{sep}:{go(n.context)}>"
        if isinstance(n, Mutilde):
            term = go(n.term)
            sep = formula()
            return f";:'{n.di.name}:{n.prop}.<{term}:{sep}:{go(n.context)}>"
        if isinstance(n, Lamda):
            return f"\\{n.di.di.name}:{n.di.prop}." + paren(go(n.term), isinstance(n.term, Sonc))
        if isinstance(n, LamdaFO):
            return f"\\{n.var}:{n.sort}." + paren(go(n.term), isinstance(n.term, Sonc))
        if isinstance(n, Admal):
            return f"\\{n.id.id.name}:{n.id.prop}." + paren(go(n.context), isinstance(n.context, (Cons, ConsFO)))
        if isinstance(n, Cons):                       # t*e, a context
            return paren(go(n.term), isinstance(n.term, Sonc)) + "*" + go(n.context)
        if isinstance(n, Sonc):                       # e*t, a term
            # unlike Fellowship, a co-abstraction ending in a destructor too (SPEC C.3, C.4)
            left = paren(go(n.context), isinstance(n.context, (Cons, ConsFO, DestructTermsPairFO))
                         or ends_in_destruct(n.context))
            return left + "*" + go(n.term)
        if isinstance(n, ConsFO):
            return f"{n.fo_term}*{go(n.context)}"
        if isinstance(n, TermsPairFO):
            return f"({n.witness},{go(n.term)})"
        if isinstance(n, DestructTermsPairFO):
            return f"({n.var}:{n.sort}).{go(n.context)}"
        if isinstance(n, Goal):
            return f"?{n.number}"
        if isinstance(n, Deleg):
            return f"!{n.number}"
        if isinstance(n, Laog):
            return f"{n.number}?"
        if isinstance(n, Geled):
            return f"{n.number}!"
        if isinstance(n, (ID, DI)):
            return str(n.name)
        raise Unprintable(f"no kernel syntax for {type(n).__name__}")

    text = go(node)
    if queue and used[0] != len(queue):
        raise Unprintable(f"{used[0]} command(s), {len(queue)} formula(s)")
    return text
