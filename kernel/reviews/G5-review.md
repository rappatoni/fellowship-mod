# Review of gate G5 (M6: the environment in the kernel; M7: the proof-state engine and the kernel backend)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-08. Packet: `G5-packet.md` at
`a5c9a95`; range `3381953..a5c9a95`. Kept short at the author's request. My script and logs
are in `G5-review-checks/`; everything was run on the Mac Mini on a fresh archive of `a5c9a95`.

## Verdict: PASS WITH CONDITIONS

The one thing this gate must establish holds: nothing enters the environment as a theorem or
a denial without the checker. I found no fault in the engine. The conditions are about how
the comparison with Fellowship classifies differences, and about four pieces of M6 and M7
that the packet defers.

## What I did, and what I did not

| Duty (PLAN §9, G5) | Done | Result |
|---|---|---|
| `qed` cannot store a theorem without the checker | read `Session::qed`, `DocEnv::add_theorem`, `enter_theorem` and the module's entry points; built the module from an engine whose `axiom x` and `moxia x` close a goal whatever `x` states (`g5.sh`, `wrong_step.py`) | with the wrong engine the steps are accepted and `qed` answers "The kernel refuses the proof: This is not trivial", for a proof and for a refutation; neither name enters the declarations. From Python a statement can enter only through `add_theorem` (which checks) or the engine's `qed` |
| The suite under the kernel backend | the whole suite with the slow tests on `fellowship`, `kernel` and `shadow` | the same failing tests on all three (the 18 known for my way of running it: the 10 of G0 and the eight that depend on how tests fall onto workers). Shadow: 366,286 commands and 6,480 environments the same, no mismatch log. Under `kernel` the fixture that fails a test on a started Fellowship process is in force |
| Does the comparison notice a wrong engine | the wrong engine above under the shadow suite, and under 300 random step sequences of seeds of mine (9000–9299) | the suite: 3 mismatches; the random sequences: 30 of 300 seeds differ. The random sequences are the instrument, as plan item 30 expected |
| Rust tests, the 98 reviewer certificates | fresh build | all pass |
| Tests weakened? | the diff of `tests/` | no: tests of Fellowship's own process are marked `fellowship` and run on that backend; nothing skipped or loosened |
| Decision 10 in DIVERGENCES | D-09, D-10 | listed |

Not done, and taken from the packet: reading `state.rs` line by line against SPEC Part B (the
engine is not trusted, and it is compared state by state on 18,067 traces); the replay of the
traces; the sweep of the 335 scripts; the benchmarks (16 µs a step, 3,200 declarations in
0.19 s); the wrong terms through both routes; the wording of each message beyond what the
suite and the sweep compare.

## Findings

1. **One random sequence of mine differs with the right engine** (seed 9155,
   `seed-9155.json`): at step 35 Fellowship accepts `axiom.` and the kernel answers "This is
   not trivial". The statement has `forall x,x:N, …`, instantiated twice before: I take it to
   be D-16 (the kernel instantiates the quantifier that remains). It surfaced only eleven
   steps later because the sequence had switched `machine quiet on`, and a quiet reply shows
   no goals. So the comparison is blind to goals while quiet, and the packet's "no
   unexplained difference in 5,000 sequences" does not hold for the next 300.
2. **The class "D-16/D-21" is decided by a pattern, not by a prediction**
   (`wrap/backends/compare.py`, `renamed`): any `elim` whose goals differ in a proposition
   that contains a name ending in a digit, or whose focused goal begins with a quantifier over
   several names, is filed there. A wrong instance by the engine at such a step would be
   filed there too. It could not make a wrong proof pass (`qed` checks), but it would be a
   fault the comparison calls a known difference.
3. **A quarter of the random sequences stop early**: after a logic switch inside a proof
   (D-18) the two are out of step and the seed ends (1,411 of 5,000 seeds; in my 300, 89).
   Only 3,468 of 5,000 were compared to their end.
4. **`enter_theorem` is public in Rust** and enters a statement unchecked; the engine's `qed`
   needs it across crates. Python cannot reach it. A remark: it could take a value that only
   a successful check produces.
5. **Deferred by the packet**: a recording still replays at `dixi` instead of using the state
   it holds; a registered debate rebuilds its declarations by replay instead of deriving its
   environment from its parent's; the wrapper still parses the printed term, the
   `proof-term-tree` of PLAN §4.4 is missing, so text is still on the path of every step in
   the wrapper; backend and route are set per process, not per session. None changes a
   verdict. All four are what M6 and M7 were to deliver for speed and for sessions side by
   side, so they must not be lost (condition 4).

## For the author

1. **The four deferrals** (finding 5): accept them for G5, due by M9 and checked at G7? I
   recommend yes; plan item 34 says so and waits for your word.
2. **Two new listed differences**, both harmless as far as I can see: D-22 (the kernel lists
   denials by name, Fellowship in an order of its own; nothing reads the order) and D-23 (the
   kernel backend's text for people has no "Natural language" paragraph and no
   `Line 1, character 1:` line; no test reads them). You see that text in the REPL: say if you
   want either back.
3. **M8** waits for your decision how the general audit on `main` (`076ba68`, plan item 33)
   comes into `kernel-rewrite`: the packet stops there, and merging `main` into the branch is
   yours to allow.

## Conditions

Before M8's own work, reported in a short note `kernel/reviews/G5-conditions.md`:

1. Commit unchanged: this review, `G5-review-checks/`, plan item 34.
2. **Seed 9155** is explained (confirm D-16 or mend the engine), and the comparison no longer
   goes blind: while `machine quiet` is on, the goals are still compared (a probe, or the
   generator does not switch it on within a proof).
3. **"D-16/D-21" by prediction**: a step is filed there only if the kernel's new goal is the
   instance SPEC A.3 gives for Fellowship's goal before the step (`aida-kernel inst`), and
   Fellowship's is the one D-16 or D-21 describes. After D-18 the comparison brings the two
   back in step (the kernel's proof is dropped as Fellowship's was) and goes on. Evidence:
   random sequences on seeds 9000–13999 with no unexplained difference, at least nine seeds
   in ten compared to their end, and the wrong engine of `g5.sh` noticed.
4. **The deferrals** of finding 5 are tasks in `tasks.org` with OUTCOME and VERIFY, blocking
   M9; the G7 packet reports each.
5. `tasks.org`: M6 and M7 are `DONE` when conditions 1 to 4 are done.
