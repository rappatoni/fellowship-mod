"""The mirror rendering: terms read left to right, contexts right to left.

A term (a proof) is written as usual, its binders on the left:

    λx:A.μα:A.<x||α> : A->A

A context (a refutation) is written as the mirror image of its dual term,
its binders on the right, read from the right:

    A-A : <α||x>.A:αμ.A:xλ

so the direction of reading tells a μ from a μ̃ and a λ from a λ̄, and the
two binders keep one letter each.  The rendering of a context is
the exact mirror image of the rendering of its dual term (core/ac/duality.py)
up to the orientation of the symbols (``MIRRORED``): tests/test_mirror.py
certifies this for every test term, the dualizer serving as the reference.

Propositions are written with ``->`` and ``-`` at the same precedence,
``->`` grouping to the right and ``-`` to the left, so that a proposition
and its dual are mirror images too.  (AIDA and Fellowship give ``-`` the
lower precedence: their ``A-B->C`` is ``A-(B->C)``, whose mirror image
would read ``C-(B->A)``.)

The rendering returns a list of tokens; ``render`` joins them.  An atom,
``P`` or ``P a``, is one token: its letters are not mirrored.  Covered: the
propositional constructors.  The first-order constructors and negation
are not (core/ac/duality.py).
"""

from __future__ import annotations

from core.ac.ast import (
    DI,
    ID,
    Admal,
    Cons,
    Context,
    Deleg,
    Geled,
    Goal,
    Lamda,
    Laog,
    Mu,
    Mutilde,
    ProofTerm,
    Sonc,
)
from core.ac.prop import BinOp, PApp, PBin, PFalse, Prop, PSym, PTrue

Tokens = list[str]

#: Symbols whose mirror image is another symbol; every other token (a name,
#: an atom, λ, μ, ".", ":", "||", "*") is its own mirror image.
MIRRORED = {
    "(": ")", ")": "(",
    "<": ">", ">": "<",
    "->": "-", "-": "->",
    "true": "false", "false": "true",
    "_T_": "_F_", "_F_": "_T_",
}


class MirrorNotSupported(NotImplementedError):
    """A constructor the mirror rendering does not cover yet."""


def mirror_tokens(tokens: Tokens) -> Tokens:
    """The mirror image of a token sequence: reversed, each symbol turned
    round.  A site ``?n`` turns into ``n?`` and ``!n`` into ``n!``."""
    out = []
    for token in reversed(tokens):
        if token in MIRRORED:
            out.append(MIRRORED[token])
        elif token[:1] in "?!" and len(token) > 1:
            out.append(token[1:] + token[0])
        elif token[-1:] in "?!" and len(token) > 1:
            out.append(token[-1] + token[:-1])
        else:
            out.append(token)
    return out


# -- propositions --------------------------------------------------------------

def prop_tokens(prop: Prop) -> Tokens:
    """A proposition, ``->`` and ``-`` at one precedence: a binary operand is
    parenthesised unless it continues its parent's grouping (the right
    operand of ``->`` an implication, the left operand of ``-`` a
    subtraction)."""
    if isinstance(prop, PTrue):
        return ["true"]
    if isinstance(prop, PFalse):
        return ["false"]
    if isinstance(prop, (PSym, PApp)):
        return [str(prop)]
    if isinstance(prop, PBin):
        left, right = prop_tokens(prop.left), prop_tokens(prop.right)
        if isinstance(prop.left, PBin) and not (prop.op is BinOp.MINUS and prop.left.op is BinOp.MINUS):
            left = ["("] + left + [")"]
        if isinstance(prop.right, PBin) and not (prop.op is BinOp.IMP and prop.right.op is BinOp.IMP):
            right = ["("] + right + [")"]
        return left + [prop.op.value] + right
    raise MirrorNotSupported(f"no mirror rendering of {type(prop).__name__} ({prop})")


def _prop(text) -> Tokens:
    return prop_tokens(text if isinstance(text, Prop) else Prop.parse(text))


# -- proof terms ---------------------------------------------------------------

def _operand(node: ProofTerm) -> Tokens:
    """An operand of ``*``: parenthesised if it is a binder, whose scope
    would otherwise run on, or itself a ``*``."""
    tokens = node_tokens(node)
    if isinstance(node, (Lamda, Admal, Mu, Mutilde, Cons, Sonc)):
        return ["("] + tokens + [")"]
    return tokens


def _command(term: ProofTerm, context: ProofTerm) -> Tokens:
    return ["<"] + term_tokens(term) + ["||"] + context_tokens(context) + [">"]


def term_tokens(node: ProofTerm) -> Tokens:
    """A term, read left to right."""
    if isinstance(node, DI):
        return [node.name]
    if isinstance(node, Goal):
        return [f"?{node.number}"]
    if isinstance(node, Deleg):
        return [f"!{node.number}"]
    if isinstance(node, Lamda):
        return ["λ", node.di.di.name, ":"] + _prop(node.di.prop) + ["."] + term_tokens(node.term)
    if isinstance(node, Mu):
        return ["μ", node.id.name, ":"] + _prop(node.prop) + ["."] + _command(node.term, node.context)
    if isinstance(node, Sonc):
        # A - B: the refutation of B, then the proof of A
        return _operand(node.context) + ["*"] + _operand(node.term)
    raise MirrorNotSupported(f"no mirror rendering of the term {type(node).__name__}")


def context_tokens(node: ProofTerm) -> Tokens:
    """A context, read right to left: its binders stand on the right."""
    if isinstance(node, ID):
        return [node.name]
    if isinstance(node, Laog):
        return [f"{node.number}?"]
    if isinstance(node, Geled):
        return [f"{node.number}!"]
    if isinstance(node, Admal):
        return context_tokens(node.context) + ["."] + _prop(node.id.prop) + [":", node.id.id.name, "λ"]
    if isinstance(node, Mutilde):
        return _command(node.term, node.context) + ["."] + _prop(node.prop) + [":", node.di.name, "μ"]
    if isinstance(node, Cons):
        # refuting A -> B, read from the right: the proof of A, then the
        # refutation of B
        return _operand(node.context) + ["*"] + _operand(node.term)
    raise MirrorNotSupported(f"no mirror rendering of the context {type(node).__name__}")


def node_tokens(node: ProofTerm) -> Tokens:
    return context_tokens(node) if isinstance(node, Context) else term_tokens(node)


def typed_tokens(node: ProofTerm, prop) -> Tokens:
    """With its proposition: ``t : A`` for a term, ``A : e`` for a context."""
    if isinstance(node, Context):
        return _prop(prop) + [":"] + context_tokens(node)
    return term_tokens(node) + [":"] + _prop(prop)


def render(node: ProofTerm, prop=None) -> str:
    """The mirror rendering as text; with ``prop``, typed."""
    tokens = typed_tokens(node, prop) if prop is not None else node_tokens(node)
    return "".join(tokens)
