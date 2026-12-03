"""The mirror rendering: terms read left to right, contexts right to left.

A term (a proof) is written as usual, its binders on the left:

    λx:A.μa:A.<x||a> : A->A

A context (a refutation) is written as the mirror image of its dual term,
its binders on the right, read from the right:

    A-A : <a||x>.A:aμ.A:xλ

so the direction of reading tells a μ from a μ̃ and a λ from a λ̄, and the
two binders keep one letter each.

The symmetry is one of terms, not of propositions: a proposition is
written as AIDA writes it, as one token, and at the mirrored position
stands its dual (core/ac/duality.py) - ``A->A`` and ``A-A`` are duals,
not mirror images of each other.  So the rendering of a context is the
exact mirror image of the rendering of its dual term, up to the
orientation of the symbols (``MIRRORED``) and with each proposition
replaced by its dual; tests/test_duality.py certifies this for every test
term, the dualizer serving as the reference.  A name, a sort and a
first-order term are letters: they keep their orientation.

The rendering returns a list of tokens; ``render`` joins them.  Covered:
the propositional and the first-order constructors.  Negation is not,
until it is a derived connective (tasks.org, aida-derived-negation).
"""

from __future__ import annotations

from core.ac.ast import (
    DI,
    ID,
    Admal,
    Cons,
    ConsFO,
    Context,
    Deleg,
    DestructTermsPairFO,
    Geled,
    Goal,
    Lamda,
    LamdaFO,
    Laog,
    Mu,
    Mutilde,
    ProofTerm,
    Sonc,
    TermsPairFO,
)
from core.ac.prop import PNeg, PQuant, Prop


class PropToken(str):
    """A proposition as one token: its mirror image is its dual."""


Tokens = list[str]

#: Symbols whose mirror image is another symbol; every other token that is
#: not a proposition (a name, a sort, a first-order term, λ, μ, ".", ":",
#: ",", "||", "*") is its own mirror image.
MIRRORED = {
    "(": ")", ")": "(",
    "<": ">", ">": "<",
    "_T_": "_F_", "_F_": "_T_",
}


class MirrorNotSupported(NotImplementedError):
    """A constructor or connective the mirror rendering does not cover yet."""


def mirror_tokens(tokens: Tokens) -> Tokens:
    """The mirror image of a token sequence: reversed, each symbol turned
    round, each proposition replaced by its dual.  A site ``?n`` turns into
    ``n?`` and ``!n`` into ``n!``."""
    from core.ac.duality import dual_text
    out = []
    for token in reversed(tokens):
        if isinstance(token, PropToken):
            out.append(PropToken(dual_text(token)))
        elif token in MIRRORED:
            out.append(MIRRORED[token])
        elif token[:1] in "?!" and len(token) > 1:
            out.append(token[1:] + token[0])
        elif token[-1:] in "?!" and len(token) > 1:
            out.append(token[-1] + token[:-1])
        else:
            out.append(token)
    return out


def _prop(text) -> PropToken:
    prop = text if isinstance(text, Prop) else Prop.parse(text)
    if _has_negation(prop):
        raise MirrorNotSupported(f"negation is not covered yet ({prop}); see aida-derived-negation")
    return PropToken(str(prop))


def _annotation(text) -> Tokens:
    """A binder's proposition, parenthesised if it is quantified: its body
    would otherwise run on into the binder's own body (AIDA's syntax asks
    the same).  The dual of a quantified proposition is quantified, so the
    rule is the same on both sides."""
    token = _prop(text)
    if isinstance(Prop.parse(token), PQuant):
        return ["(", token, ")"]
    return [token]


def _has_negation(prop: Prop) -> bool:
    if isinstance(prop, PNeg):
        return True
    return any(_has_negation(part) for part in (getattr(prop, "left", None), getattr(prop, "right", None),
                                                 getattr(prop, "body", None)) if part is not None)


# -- proof terms ---------------------------------------------------------------

def _operand(node: ProofTerm) -> Tokens:
    """An operand of ``*``: parenthesised if it is a binder, whose scope
    would otherwise run on, or itself a ``*``."""
    tokens = node_tokens(node)
    if isinstance(node, (Lamda, Admal, Mu, Mutilde, Cons, Sonc, LamdaFO, DestructTermsPairFO)):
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
        return ["λ", node.di.di.name, ":"] + _annotation(node.di.prop) + ["."] + term_tokens(node.term)
    if isinstance(node, Mu):
        return ["μ", node.id.name, ":"] + _annotation(node.prop) + ["."] + _command(node.term, node.context)
    if isinstance(node, Sonc):
        # A - B: the refutation of B, then the proof of A
        return _operand(node.context) + ["*"] + _operand(node.term)
    if isinstance(node, LamdaFO):
        # forall introduction, an eigenvariable of a sort
        return ["λ", node.var, ":", str(node.sort), "."] + term_tokens(node.term)
    if isinstance(node, TermsPairFO):
        # exists introduction: the witness, then the proof of its instance
        return ["(", str(node.witness), ","] + term_tokens(node.term) + [")"]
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
        return context_tokens(node.context) + ["."] + _annotation(node.id.prop) + [":", node.id.id.name, "λ"]
    if isinstance(node, Mutilde):
        return _command(node.term, node.context) + ["."] + _annotation(node.prop) + [":", node.di.name, "μ"]
    if isinstance(node, Cons):
        # refuting A -> B, read from the right: the proof of A, then the
        # refutation of B
        return _operand(node.context) + ["*"] + _operand(node.term)
    if isinstance(node, DestructTermsPairFO):
        # exists elimination, read from the right: the eigenvariable, then
        # the refutation of the body
        return context_tokens(node.context) + [".", str(node.sort), ":", node.var, "λ"]
    if isinstance(node, ConsFO):
        # forall elimination, read from the right: the instance, then the
        # refutation of the body at it
        return ["("] + context_tokens(node.context) + [",", str(node.fo_term), ")"]
    raise MirrorNotSupported(f"no mirror rendering of the context {type(node).__name__}")


def node_tokens(node: ProofTerm) -> Tokens:
    return context_tokens(node) if isinstance(node, Context) else term_tokens(node)


def typed_tokens(node: ProofTerm, prop) -> Tokens:
    """With its proposition: ``t : A`` for a term, ``A : e`` for a context."""
    if isinstance(node, Context):
        return [_prop(prop), ":"] + context_tokens(node)
    return term_tokens(node) + [":", _prop(prop)]


def render(node: ProofTerm, prop=None) -> str:
    """The mirror rendering as text; with ``prop``, typed."""
    tokens = typed_tokens(node, prop) if prop is not None else node_tokens(node)
    return "".join(tokens)
