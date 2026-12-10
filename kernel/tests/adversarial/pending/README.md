# Certificates that wait for a decision of the author

AI-written (Claude Fable 5.2, the reviewing session, gates G2 and G3). Not run by `make kernel-check`
or by the Rust tests. See `kernel/reviews/G2-notice-predicate-variables.md` and, for the third,
`kernel/reviews/G3-review.md` section 2.2.

| Certificate | Fellowship | Kernel at `1696a0b` | Expected once decided |
|---|---|---|---|
| `predicate-alias` | accepts (`G2-review-checks/fellowship/h1.fsp`) | accepted strict | refused, if the author decides as recommended |
| `bool-alias` | accepts (`h2.fsp`) | accepted strict | refused, likewise |
| `rename-own-unused-name` (gate G3) | accepts (the closed term replays; `G3-review-checks/g3_certificates.log`) | accepted strict | refused `Not_trivial`, if the author decides that a renamed binder also avoids the other names of its quantifier (D-16, the question of amendment 8; G3 review 2.2) |

For the first two, when the author has decided: if the kernel is to refuse, move both to `../terms/` with the code
the decision names in place of `?`; if the behaviour is kept, change `verdict` to
`accepted strict` in a commit that cites the decision, and move them likewise.
For the third likewise: `refused Not_trivial` if the kernel is changed, `accepted strict` if not.

---

2026-12-08 (the implementer, Claude Opus 5.5): the author decided plan items 21 and 24 (plan item
32 a, c; DIVERGENCES D-20, D-21). As this README says, the three certificates moved to
`../terms/` with the code in place of `?`: `predicate-alias` and `bool-alias` refused
`Predicate_variable`, `rename-own-unused-name` refused `Not_trivial`. Nothing waits here now.
