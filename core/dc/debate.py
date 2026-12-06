"""Debates: named, ordered selections of a document's arguments
(author, 2026-10-08; tasks.org, aida-debate-objects).

A debate is a *recipe*, recorded in a script as

    debate pro|con open|closed NAME : ISSUE.
    arg1.
    [VERB] arg2 arg1.
    ...
    cedat tempus.

- The **issue** is ISSUE proved (onus ``pro``) or refuted (``con``); the
  opening move must be an argument for that statement.
- The **scope** is the set of arguments the debate is compiled from.
  ``closed``: the arguments of its moves and, transitively, every
  argument they cite; ``open``: the whole document.  The strict store
  (declarations, the theorems Fellowship holds) is always in scope.
  Inside the scope conflicts arise by proposition identity, as in the
  document: a move attacks or supports wherever its conclusion fits.
- The **order** of the moves biases the term towards the debate's own
  arguments: the term is unfolded for the opening argument (on top of
  the issue's stack, its sites as it wrote them), and at every statement
  the moved arguments stand above the others, the last uttered outermost
  (judged first); in an open scope the arguments nobody moved stay
  below, in registration order (core/dc/unfold.py, ``order``).
- A **verb** only checks: the target must be an earlier move and have a
  node the mover's conclusion can attack or support, of the kind the
  verb names (``VERBS``).  The nodes of an argument are its sites, its
  conclusion and, since 2026-10-16, its exposed nodes - the axioms it
  applies, its lemmas, its lambdas (kind ``derivation``; tasks.org,
  aida-rational-closure) - which ``attack`` and ``support`` reach, while
  the verbs that name a site kind do not.  A generic mover (an argument
  about a referent, ``P [?x]``) reaches a node at any instance of its
  conclusion (``mover_statements``).  A move without a verb is checked
  for nothing - a non sequitur is allowed, and simply joins the scope.

A debate never contributes to the document graph: its term is compiled
on demand from the recipe and the document as they stand.
"""

from dataclasses import dataclass, field
from typing import Any, Callable, Iterable, Optional

from core.dc.debate_graph import DebateGraph, canonical_prop
from core.dc.unfold import Unfolder, contrary

ONUS = ("pro", "con")
SCOPES = ("open", "closed")

#: verb -> (relation, the kind of node it needs on the target; None: either)
VERBS = {
    "attack": ("attack", None),
    "rebut": ("attack", "obligation"),
    "undermine": ("attack", "presumption"),
    "undercut": ("attack", "presumption"),
    "support": ("support", None),
    "buttress": ("support", "obligation"),
    "reinforce": ("support", "obligation"),
    "undergird": ("support", "presumption"),
}


class DebateError(ValueError):
    """A debate or one of its moves is refused."""


@dataclass
class Move:
    argument: str
    verb: Optional[str] = None
    target: Optional[str] = None

    def __str__(self):
        words = ([self.verb] if self.verb else []) + [self.argument] + ([self.target] if self.target else [])
        return " ".join(words) + "."


@dataclass
class Debate:
    name: str
    issue_prop: str
    onus: str
    scope: str
    moves: list = field(default_factory=list)
    #: False while the debate is being recorded (before ``cedat tempus.``)
    finished: bool = False
    #: cache: (document revision, number of moves) -> term
    _term: tuple = field(default=None, repr=False, compare=False)
    #: the cached term (``_term``) that passed the type check, so a query on
    #: the same state does not replay it again (aida-debate-typecheck-cache)
    _checked: object = field(default=None, repr=False, compare=False)
    labelled_nf: object = field(default=None, repr=False, compare=False)
    labelled_nf_revision: object = field(default=None, repr=False, compare=False)
    #: caches for the commands on an argument while the debate is recorded
    #: (its context): {argument: (document revision, moves, term)} and
    #: {argument: (document revision, moves, normal form)}
    argument_terms: dict = field(default_factory=dict, repr=False, compare=False)
    argument_nfs: dict = field(default_factory=dict, repr=False, compare=False)

    def __post_init__(self):
        if self.onus not in ONUS:
            raise DebateError(f"debate '{self.name}': the onus is pro or con, not '{self.onus}'.")
        if self.scope not in SCOPES:
            raise DebateError(f"debate '{self.name}': the scope is open or closed, not '{self.scope}'.")

    @property
    def issue(self):
        """The statement the debate is about: (canonical key, side)."""
        return (canonical_prop(self.issue_prop), "term" if self.onus == "pro" else "context")

    @property
    def arguments(self) -> list:
        """The moved arguments, in utterance order, each once."""
        return list(dict.fromkeys(m.argument for m in self.moves))

    def order(self) -> dict:
        """{argument: rank} for the unfolder; a re-uttered argument takes
        its last rank."""
        return {m.argument: k for k, m in enumerate(self.moves, 1)}

    def header(self) -> str:
        return f"debate {self.onus} {self.scope} {self.name} : {self.issue_prop}."


@dataclass
class RegisteredDebate(Debate):
    """A debate registered by its term (tasks.org, aida-registered-debates):
    ``register debate NAME : ISSUE.``, its own declarations, ``term "…".``,
    ``cedat tempus.``.  It lives in a session of its own (``debate_session``,
    wrap/debate_session.py) under its local names (``local``: {name as
    written: DEBATE__name}, wrap/prefix.py).  The term was given, so it is
    the debate's record: its graph is compiled from it once, at
    registration, and its evaluations are kept for good - the term and the
    declarations it rests on cannot change."""

    #: the given term, rewritten into the paper shapes if ``legacy``,
    #: renamed, type-checked and enriched in the debate's session
    given_term: Any = field(default=None, repr=False, compare=False)
    record_graph: Any = field(default=None, repr=False, compare=False)
    record_labels: Any = field(default=None, repr=False, compare=False)
    debate_session: Any = field(default=None, repr=False, compare=False)
    local: dict = field(default_factory=dict, repr=False, compare=False)
    legacy: bool = False
    #: evaluations by (mode, semantics, base, witness, undecided)
    evaluations: dict = field(default_factory=dict, repr=False, compare=False)
    #: the arguments cut from the term (core/dc/extract.py): {edge of the
    #: record graph: argument in the debate's session}; they are its moves
    extracted: dict = field(default_factory=dict, repr=False, compare=False)
    #: {argument: why the debate's session refused it}
    refused: dict = field(default_factory=dict, repr=False, compare=False)
    #: the given term against what its arguments unfold to
    #: (core/dc/roundtrip.py, RoundTrip), or None if they were not unfolded
    roundtrip: Any = field(default=None, repr=False, compare=False)
    #: an extension (``debate NAME extends PARENT.``): the registered debate
    #: or extension it extends.  It has no term of its own: its session
    #: starts with the parent's declarations, arguments and moves, and what
    #: it answers is compiled from them, with what it adds.
    parent: Optional[str] = None
    #: an imported debate's provenance: the importer's language, source and
    #: text, its blocks and binders mapped to the source, and each extracted
    #: argument's binders so mapped (Service.import_debate)
    provenance: Optional[dict] = field(default=None, repr=False, compare=False)

    @property
    def extension(self) -> bool:
        return self.parent is not None

    def header(self) -> str:
        if self.extension:
            return f"debate {self.name} extends {self.parent}."
        return f"register debate {self.name}{' legacy' if self.legacy else ''} : {self.issue_prop}."


def scope_names(debate: Debate, cited: Callable[[str], Iterable[str]]) -> list:
    """The closed scope: the moved arguments and, transitively, the ones
    they cite (``cited(name)``: the names that argument cites)."""
    found, todo = [], list(debate.arguments)
    while todo:
        name = todo.pop(0)
        if name in found:
            continue
        found.append(name)
        todo.extend(n for n in cited(name) if n not in found)
    return found


def _own_edges(graph: DebateGraph, name: str) -> list:
    """The edges compiled from the argument ``name``: its own and its
    subarguments' (``name.λk``, ``name.supporterk`` ...)."""
    return [e for e in graph.edges if e.name == name or e.name.startswith(name + ".")]


def argument_statement(graph: DebateGraph, name: str):
    """The statement the argument ``name`` concludes, read off its edge;
    None if it has none (refused at registration)."""
    for edge in graph.edges:
        if edge.name == name and edge.role != "subargument":
            return (edge.target_key, edge.target_side)
    return None


def target_nodes(graph: DebateGraph, name: str, conclusion=None) -> set:
    """{(statement, kind)}: what of the argument ``name`` a move can reach
    - the sites of its body and subarguments (obligations and
    presumptions), its exposed nodes (``derivation``: an axiom it
    applies, a lemma, a lambda - a ``subargument`` source of one of its
    edges; the horn rule, core/dc/debate_graph.py), and its conclusion
    with the kind of its statement's root (a presumption if something in
    ``graph`` presumes it).  An argument that is a bare claim compiles to
    no edge, only a default marker; its ``conclusion`` is then given by
    the caller.  An intermediate conclusion on the spine is no node, by
    decision (aida-curried-intermediate-conclusions)."""
    nodes = set()
    for edge in _own_edges(graph, name):
        for source in edge.sources:
            if source.kind in ("obligation", "presumption"):
                nodes.add(((source.key, source.side), source.kind))
            elif source.kind == "subargument":
                nodes.add(((source.key, source.side), "derivation"))
    conclusion = conclusion or argument_statement(graph, name)
    if conclusion is not None:
        kind = "presumption" if "presumption" in graph.defaults.get(conclusion, ()) else "obligation"
        nodes.add((conclusion, kind))
    return nodes


def check_opening(debate: Debate, graph: DebateGraph, name: str, statement_of) -> None:
    """``statement_of(name)``: the statement a registered argument
    concludes, None for a name that is not one."""
    statement = statement_of(name)
    if statement is None:
        raise DebateError(f"debate '{debate.name}': '{name}' is not a registered argument.")
    if statement != debate.issue:
        want = "an argument for" if debate.onus == "pro" else "a counterargument to"
        raise DebateError(
            f"debate '{debate.name}': the opening move must be {want} {debate.issue_prop}; "
            f"'{name}' concludes {_show(graph, statement)}.")


def mover_statements(graph: DebateGraph, name: str, conclusion) -> set:
    """The statements the argument ``name`` bears on as a mover: its
    ``conclusion`` and, for a generic argument (one about a referent,
    ``P [?x]``), each instance of it in ``graph`` - the target of a copy
    of its edge (``Edge.generic``), or, for a bare claim, which compiles
    to no edge, a statement it asserts (``asserted_by``, which
    ``DebateGraph.instantiate`` extends to the instances)."""
    found = {conclusion}
    for edge in graph.edges:
        if edge.name == name and edge.generic is not None and edge.role != "subargument":
            found.add((edge.target_key, edge.target_side))
    found.update(statement for statement, names in graph.asserted_by.items() if name in names)
    return found


def check_move(debate: Debate, graph: DebateGraph, move: Move, statement_of) -> None:
    """Refuse a move that the debate cannot take: a name that is not a
    registered argument, a target that was not moved before, or a verb
    whose target lacks a node of the kind it needs."""
    mover = statement_of(move.argument)
    if mover is None:
        raise DebateError(f"debate '{debate.name}': '{move.argument}' is not a registered argument.")
    if move.target is None:
        if move.verb is not None:
            raise DebateError(f"debate '{debate.name}': '{move.verb}' needs a target: "
                              f"{move.verb} {move.argument} TARGET.")
        return
    if move.target not in debate.arguments:
        raise DebateError(f"debate '{debate.name}': '{move.target}' is not a move of the debate yet; "
                          f"a move can only answer an earlier one.")
    if move.verb is None:
        return
    relation, kind = VERBS[move.verb]
    wanted = contrary(mover) if relation == "attack" else mover
    # A generic mover bears on the target at any instance of its statement.
    reach = {contrary(m) if relation == "attack" else m
             for m in mover_statements(graph, move.argument, mover)}
    nodes = target_nodes(graph, move.target, statement_of(move.target))
    if not any(s in reach and (kind is None or k == kind) for s, k in nodes):
        what = {None: "node", "obligation": "obligation", "presumption": "presumption"}[kind]
        raise DebateError(
            f"debate '{debate.name}': {move.verb}: '{move.argument}' concludes "
            f"{_show(graph, mover)}, but '{move.target}' has no {what} on "
            f"{_show(graph, wanted)} to {relation}.")


def unfold_debate(graph: DebateGraph, debate: Debate, subarguments="default"):
    """The debate's term, unfolded from ``graph`` (the scope's graph) for
    its opening argument: the opening on top of the issue's stack, the
    sites of its body keeping the kinds it wrote (as ``unfold argument``),
    and at every statement the moved arguments above the others, the last
    uttered outermost.  An opening that is a bare claim has no edge (only
    a default marker): the term is then the issue's, ordered alike."""
    from core.dc.unfold import _shown, argument_edge
    unfolder = Unfolder(graph, order=debate.order(), subarguments=subarguments,
                        primacy={m.argument for m in debate.moves})
    edge = argument_edge(graph, debate.moves[0].argument) if debate.moves else None
    if edge is not None and (edge.target_key, edge.target_side) == debate.issue:
        return _shown(unfolder.unfold_argument(edge))
    return _shown(unfolder.unfold(debate.issue))


def unfold_in_debate(graph: DebateGraph, debate: Debate, argument: str, statement,
                     subarguments="default"):
    """The term unfolded for ``argument`` in the debate's context: from
    ``graph`` (the scope's graph), the argument on top of the stack of its
    statement as ``unfold argument`` puts it, and at every statement the
    moved arguments above the others, the last uttered outermost, as in
    the debate's own term.  For the opening argument of a debate about its
    statement this is the debate's term.  An argument without an edge of
    its own gets its statement's term, ordered alike."""
    from core.dc.unfold import _shown, argument_edge
    unfolder = Unfolder(graph, order=debate.order(), subarguments=subarguments,
                        primacy={m.argument for m in debate.moves} | {argument})
    edge = argument_edge(graph, argument)
    if edge is not None:
        return _shown(unfolder.unfold_argument(edge))
    return _shown(unfolder.unfold(statement))


def _show(graph: DebateGraph, statement) -> str:
    key, side = statement
    prop = graph.nodes.get(key, key)
    return f":{prop}" if side == "term" else f"{prop}:"
