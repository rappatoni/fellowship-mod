"""Duality: propositions and proof terms mapped to their duals.

The two halves of the λμμ̃ syntax are duals of each other: a term (a proof)
of a proposition A corresponds to a context (a refutation) of its dual
A*, and the other way round.

Propositions.  Atoms are their own duals; the connectives and the
quantifiers swap:

    (A -> B)* = B* - A*              (A - B)* = B* -> A*
    true*     = false                false*   = true
    (forall x:S, A)* = exists x:S, A*  (exists x:S, A)* = forall x:S, A*
    (~A)*     = -(A*)                (-A)*    = ~(A*)

Negation ``~A := A -> false`` and co-negation ``-A := true - A`` are the
wrapper's derived connectives (core/ac/derived.py); each is the dual of the
other, as their definitions are: (A -> false)* = true - A*.

so "((P->Q)->P)->P" has the dual "P-(P-(Q-P))".  Classically A* is
equivalent to the negation of A with every atom negated,
so A is valid exactly when A* is contradictory - a proof of A and a
refutation of A* exist together (tests/test_duality.py checks both: by
truth tables, and by replaying the dual of a proof of A through
Fellowship as a refutation of A*).

Proof terms.  Every constructor has a dual of the other kind; a variable
keeps its name and changes its kind:

    x (term variable)        <->  x (context variable)
    ?n (owed proof)          <->  n? (owed refutation)
    !n (presumed proof)      <->  n! (presumed refutation)
    _T_                      <->  _F_
    λx:A.t                   <->  λ̄x:A*.t*
    μα:A.<t||e>              <->  μ̃α:A*.<e*||t*>
    c*t  (subtraction intro) <->  t*c (stack): Sonc(c, t) <-> Cons(c*, t*)
    λx:S.t   (forall intro)  <->  (x:S).t* (exists elim)
    (w,t)    (exists intro)  <->  w*t* (forall elim)

A first-order variable, sort and term are not proof terms and stay as
they are.  A proof term holds only Fellowship's constructors - a derived
connective has no constructor of its own (tasks.org, aida-derived-negation)
- so the derived connectives appear only in its propositions.
"""

from __future__ import annotations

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
    Hyp,
    Lamda,
    LamdaFO,
    Laog,
    Mu,
    Mutilde,
    ProofTerm,
    Pyh,
    Sonc,
    TermsPairFO,
)
from core.ac.prop import (
    PCoNeg,
    PNeg,
    BinOp,
    PApp,
    PBin,
    PFalse,
    PQuant,
    Prop,
    PSym,
    PTrue,
    Quantifier,
)

#: The proof and refutation constants: true's constructor, false's eliminator.
TRUE_CONSTRUCTOR, FALSE_ELIMINATOR = "_T_", "_F_"


class DualityNotSupported(NotImplementedError):
    """A connective or constructor whose dual is not defined yet."""


def dual_prop(prop: Prop) -> Prop:
    """The dual of a proposition (see the module docstring)."""
    if isinstance(prop, (PSym, PApp)):
        return prop
    if isinstance(prop, PTrue):
        return PFalse()
    if isinstance(prop, PFalse):
        return PTrue()
    if isinstance(prop, PBin):
        flipped = BinOp.MINUS if prop.op is BinOp.IMP else BinOp.IMP
        return PBin(dual_prop(prop.right), flipped, dual_prop(prop.left))
    if isinstance(prop, PQuant):
        flipped = Quantifier.EXISTS if prop.quantifier is Quantifier.FORALL else Quantifier.FORALL
        return PQuant(flipped, prop.names, prop.sort, dual_prop(prop.body))
    if isinstance(prop, PNeg):
        return PCoNeg(dual_prop(prop.body))
    if isinstance(prop, PCoNeg):
        return PNeg(dual_prop(prop.body))
    raise DualityNotSupported(f"no dual for {type(prop).__name__} ({prop})")


def dual_text(prop: str | None) -> str | None:
    """``dual_prop`` on a proposition as AIDA prints it."""
    return None if prop is None else str(dual_prop(Prop.parse(prop)))


def dual_term(node: ProofTerm) -> ProofTerm:
    """The dual of a proof term: a term becomes a context and a context a
    term (see the module docstring).  The result is a fresh tree."""
    if isinstance(node, DI):
        name = FALSE_ELIMINATOR if node.name == TRUE_CONSTRUCTOR else node.name
        return ID(name, dual_text(node.prop))
    if isinstance(node, ID):
        name = TRUE_CONSTRUCTOR if node.name == FALSE_ELIMINATOR else node.name
        return DI(name, dual_text(node.prop))
    if isinstance(node, Goal):
        return Laog(node.number, dual_text(node.prop))
    if isinstance(node, Laog):
        return Goal(node.number, dual_text(node.prop))
    if isinstance(node, Deleg):
        return Geled(node.number, dual_text(node.prop))
    if isinstance(node, Geled):
        return Deleg(node.number, dual_text(node.prop))
    if isinstance(node, Mu):
        return Mutilde(DI(node.id.name, dual_text(node.id.prop)), dual_text(node.prop),
                       dual_term(node.context), dual_term(node.term))
    if isinstance(node, Mutilde):
        return Mu(ID(node.di.name, dual_text(node.di.prop)), dual_text(node.prop),
                  dual_term(node.context), dual_term(node.term))
    if isinstance(node, Lamda):
        hyp = node.di
        return Admal(Pyh(ID(hyp.di.name, dual_text(hyp.di.prop)), dual_text(hyp.prop)),
                     dual_term(node.term))
    if isinstance(node, Admal):
        pyh = node.id
        return Lamda(Hyp(DI(pyh.id.name, dual_text(pyh.id.prop)), dual_text(pyh.prop)),
                     dual_term(node.context))
    if isinstance(node, Cons):
        # Cons(t, e) refutes A -> B (t : A, e refutes B); its dual proves
        # B* - A*: a refutation of A* (t*) and a proof of B* (e*).
        return Sonc(dual_term(node.term), dual_term(node.context))
    if isinstance(node, Sonc):
        return Cons(dual_term(node.context), dual_term(node.term))
    # LamdaFO(x:S, t) proves forall x:S, A (t : A); its dual refutes
    # exists x:S, A* (t* refutes A*).  TermsPairFO(w, t) proves
    # exists x, A (t : A[w/x]); its dual refutes forall x, A*.
    if isinstance(node, LamdaFO):
        return DestructTermsPairFO(node.var, node.sort, dual_term(node.term))
    if isinstance(node, DestructTermsPairFO):
        return LamdaFO(node.var, node.sort, dual_term(node.context))
    if isinstance(node, TermsPairFO):
        return ConsFO(node.witness, dual_term(node.term))
    if isinstance(node, ConsFO):
        return TermsPairFO(node.fo_term, dual_term(node.context))
    raise DualityNotSupported(f"no dual for {type(node).__name__}")
