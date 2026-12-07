"""Hand-made statements with a known status, through `aida-kernel tptp` and Vampire (gate G3:
"check the TPTP encoding on hand-made problems with known status").  The term of each
certificate is a site: the writer reads the declarations and the statement only.
    tptp_known.py KERNEL_BIN OUTDIR
AI-written (Claude Fable 5.2, the reviewing session)."""
import pathlib, subprocess, sys, re
kernel, out = sys.argv[1], pathlib.Path(sys.argv[2]); out.mkdir(parents=True, exist_ok=True)
FO = ["declare N, M : type.", "declare P, Q : N -> bool.", "declare R : N -> N -> bool.", "declare S : N -> M -> bool.",
      "declare c, d : N.", "declare m : M.", "declare f : N -> N.", "declare g : N -> N -> N.", "declare A, B : bool."]
T, C, X = "Theorem", "CounterSatisfiable", "refused"
# name, extra declarations, kind (theorem|antitheorem), statement, expected
CASES = [
 ("instance", [], "theorem", "(forall x:N, P [x]) -> P [c]", T),
 ("generalise-a-constant", [], "theorem", "P [c] -> forall x:N, P [x]", C),
 ("drinker", [], "theorem", "exists x:N, (P [x] -> forall y:N, P [y])", T),
 ("exists-forall-swap", [], "theorem", "(forall x:N, exists y:N, R [x] [y]) -> exists y:N, forall x:N, R [x] [y]", C),
 ("forall-exists-swap", [], "theorem", "(exists y:N, forall x:N, R [x] [y]) -> forall x:N, exists y:N, R [x] [y]", T),
 ("bound-name-hides-a-constant", ["declare ax : (P [c])."], "theorem", "forall c:N, P [c]", C),
 ("constant-under-another-binder", ["declare ax : (P [c])."], "theorem", "forall x:N, P [c]", T),
 ("several-names-symmetric", [], "theorem", "forall x,y:N, (R [x] [y] -> R [y] [x])", C),
 ("several-names-identity", [], "theorem", "forall x,y:N, (R [x] [y] -> R [x] [y])", T),
 ("repeated-name-inner-binds", ["declare ax : (forall z:N, R [z] [z])."], "theorem", "forall x,x:N, R [x] [x]", T),
 ("repeated-name-not-the-outer", ["declare ax : (forall z:N, R [c] [z])."], "theorem", "forall x:N, forall x:N, R [x] [x]", C),
 ("nested-same-name", ["declare ax : (forall z:N, R [z] [z])."], "theorem", "forall x:N, (P [x] -> forall x:N, R [x] [x])", T),
 ("function-nested", ["declare ax : (forall x:N, P [x])."], "theorem", "P [f (f c)]", T),
 ("function-two-arguments-order", ["declare ax : (forall x:N, R [g x c] [x])."], "theorem", "R [g d c] [d]", T),
 ("function-two-arguments-swapped", ["declare ax : (forall x:N, R [g x c] [x])."], "theorem", "R [g c d] [d]", C),
 ("predicate-arguments-order", ["declare ax : (R [c] [d])."], "theorem", "R [d] [c]", C),
 ("two-sorts", ["declare ax : (forall x:N, forall y:M, S [x] [y])."], "theorem", "forall x:N, exists y:M, S [x] [y]", T),
 ("two-sorts-not-from-one-instance", ["declare ax : (S [c] [m])."], "theorem", "forall x:N, exists y:M, S [x] [y]", C),
 ("subtraction-intro", [], "theorem", "A -> (A - false)", T),
 ("subtraction-is-not-its-right-part", [], "theorem", "(A - B) -> B", C),
 ("subtraction-gives-left", [], "theorem", "(A - B) -> A", T),
 ("subtraction-refuted", [], "antitheorem", "A - A", T),
 ("subtraction-not-refutable", [], "antitheorem", "A - B", C),
 ("subtraction-under-quantifier", ["declare ax : (forall x:N, (P [x] - Q [x]))."], "antitheorem", "Q [c]", T),
 ("denial-refutes", ["deny dn : (A)."], "antitheorem", "A", T),
 ("denial-does-not-prove", ["deny dn : (A)."], "theorem", "A", C),
 ("denial-proves-negation", ["deny dn : (A)."], "theorem", "A -> false", T),
 ("denial-of-instance-refutes-forall", ["deny dn : (P [c])."], "antitheorem", "forall x:N, P [x]", T),
 ("denial-of-instance-does-not-refute-exists", ["deny dn : (P [c])."], "antitheorem", "exists x:N, P [x]", C),
 ("antitheorem-of-a-provable", ["declare ax : (A)."], "antitheorem", "A -> A", C),
 ("exists-left", [], "theorem", "(exists x:N, P [x]) -> ((forall y:N, (P [y] -> A)) -> A)", T),
 ("true", [], "theorem", "true", T),
 ("false-not-provable", [], "theorem", "false", C),
 ("false-refuted", [], "antitheorem", "false", T),
 ("true-not-refutable", [], "antitheorem", "true", C),
 ("peirce", [], "theorem", "((A -> B) -> A) -> A", T),
 ("empty-sort-exists", ["declare E : type."], "theorem", "exists x:E, true", T),   # TFF: every type is inhabited
 ("quantifier-over-bool", [], "theorem", "forall p:bool, (p -> p)", X),
 ("quantifier-over-a-predicate", [], "theorem", "forall p:N->bool, forall y:N, (p [y] -> p [y])", X),
 ("quantifier-over-a-function", [], "theorem", "forall h:N->N, (P [h c] -> P [h c])", X),
 ("quantifier-over-a-sort", [], "theorem", "forall T:type, A", X),
 ("constant-used-as-a-sort", ["declare e : c."], "theorem", "A -> A", X),   # D-05
 ("axiom-declared-twice", ["declare ax : (A).", "declare ax : (B)."], "theorem", "A", C),
 ("axiom-declared-twice-in-force", ["declare ax : (A).", "declare ax : (B)."], "theorem", "B", T),
 ("constant-declared-twice", ["declare k : N.", "declare k : M."], "theorem", "A -> A", X),   # a symbol cannot be declared twice (Name_clash)
]
def vampire(p):
    r = subprocess.run(["vampire", "--mode", "casc", "-t", "10", str(p)], capture_output=True, text=True, timeout=60)
    m = re.search(r"SZS status (\w+)", r.stdout + r.stderr)
    return m.group(1) if m else "no status: " + (r.stdout + r.stderr).strip()[-120:]
bad = 0
print("| Case | Statement | Expected | Got |\n|---|---|---|---|")
for name, extra, kind, stmt, expected in CASES:
    side = "proof" if kind == "theorem" else "refutation"
    term = "?1" if kind == "theorem" else "1?"
    cert = out / f"{name}.cert"
    cert.write_text("\n".join(["aida-certificate 1", f"id {name}", "logic lk full", *FO, *extra,
                               f"statement {kind} t : ({stmt}).", f"side {side}", f"term {term}", "verdict accepted open", ""]))
    r = subprocess.run([kernel, "tptp", str(cert)], capture_output=True, text=True)
    if r.returncode:
        got = "refused: " + (r.stderr or r.stdout).strip().splitlines()[-1].split(".cert: ")[-1][:90]
        ok = expected == X
    else:
        (out / f"{name}.p").write_text(r.stdout)
        got = vampire(out / f"{name}.p"); ok = got == expected
    bad += not ok
    print(f"| {name} | `{kind} {stmt}`{' with ' + '; '.join(e[8:].rstrip('.') for e in extra) if extra else ''} | {expected} | {got}{'' if ok else '  **UNEXPECTED**'} |")
print(f"\n{len(CASES)} cases, {bad} unexpected")
