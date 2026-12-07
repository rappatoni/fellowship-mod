# Certificates that wait for a decision of the author

AI-written (Claude Fable 5.2, the reviewing session, gate G2). Not run by `make kernel-check`
or by the Rust tests. See `kernel/reviews/G2-notice-predicate-variables.md`.

| Certificate | Fellowship | Kernel at `1696a0b` | Expected once decided |
|---|---|---|---|
| `predicate-alias` | accepts (`G2-review-checks/fellowship/h1.fsp`) | accepted strict | refused, if the author decides as recommended |
| `bool-alias` | accepts (`h2.fsp`) | accepted strict | refused, likewise |

When the author has decided: if the kernel is to refuse, move both to `../terms/` with the code
the decision names in place of `?`; if the behaviour is kept, change `verdict` to
`accepted strict` in a commit that cites the decision, and move them likewise.
