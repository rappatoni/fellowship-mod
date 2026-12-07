"""Adversarial certificates of gate G3: capture and the fresh-variable conditions (PLAN §9, G3).
Writes them to OUT, runs `aida-kernel check` on each, and sends every accepted one through the
closing, Fellowship, Rocq and Vampire (`triple_check.check_one`); for a refused one whose
statement does not follow, Vampire is asked for a counter-model of the statement.
    g3_certificates.py KERNEL_BIN FSP OUT WORK
AI-written (Claude Fable 5.2, the reviewing session)."""
import pathlib, subprocess, sys, re, json
kernel, fsp, out, work = sys.argv[1], sys.argv[2], pathlib.Path(sys.argv[3]), pathlib.Path(sys.argv[4])
sys.path.insert(0, str(pathlib.Path(kernel).resolve().parents[2] / "tools"))
import triple_check
out.mkdir(parents=True, exist_ok=True); work.mkdir(parents=True, exist_ok=True)
D = ["declare N, M : type.", "declare P, Q : N -> bool.", "declare R : N -> N -> bool.",
     "declare T : N -> N -> N -> bool.", "declare c, d : N.", "declare f : N -> N.",
     "declare g : N -> N -> N.", "declare A, B : bool."]
DR = "exists x:N,(P x->forall y:N,P y)"
# name, logic, extra declarations, kind, statement (command syntax), term, verdict, note
C = [
 # --- the names the instance chooses (SPEC A.3, D-16, amendment 8): a leaf is compared literally
 ("rename-first-variant", "lk full", ["declare ax : (forall a:N, forall x:N, R [a] [x])."], "theorem",
  "forall x:N, forall x2:N, R [x] [x2]", r"\x:N.;:k:forall x2:N,R x x2.<ax:forall a:N,forall x:N,R a x:x*k>", "accepted strict",
  "instance of ax at x renames its binder x to x2"),
 ("rename-not-another-variant", "lk full", ["declare ax : (forall a:N, forall x:N, R [a] [x])."], "theorem",
  "forall x:N, forall x3:N, R [x] [x3]", r"\x:N.;:k:forall x3:N,R x x3.<ax:forall a:N,forall x:N,R a x:x*k>", "refused Not_trivial",
  "the instance is forall x2, not forall x3: literal identity at the leaf"),
 ("rename-variant-taken", "lk full", ["declare ax : (forall b:N, forall a:N, forall x:N, T [a] [x] [b])."], "theorem",
  "forall x2:N, forall x:N, forall x3:N, T [x] [x3] [x2]", r"\x2:N.\x:N.;:k:forall x3:N,T x x3 x2.<ax:forall b:N,forall a:N,forall x:N,T a x b:x2*x*k>", "accepted strict",
  "x2 is free in the body, so the binder x becomes x3"),
 ("rename-variant-in-the-witness", "lk full", ["declare ax : (forall a:N, forall x:N, R [a] [x])."], "theorem",
  "forall x:N, forall x2:N, forall x3:N, R [g x x2] [x3]", r"\x:N.\x2:N.;:k:forall x3:N,R (g x x2) x3.<ax:forall a:N,forall x:N,R a x:(g x x2)*k>", "accepted strict",
  "the witness g x x2 names the binder x and its first variant x2: the binder becomes x3"),
 ("rename-variant-in-the-witness-captured", "lk full", ["declare ax : (forall a:N, forall x:N, R [a] [x])."], "theorem",
  "forall x:N, forall x2:N, forall x3:N, R [g x x3] [x3]", r"\x:N.\x2:N.;:k:forall x3:N,R (g x x3) x3.<ax:forall a:N,forall x:N,R a x:(g x x2)*k>", "refused Not_trivial",
  "the statement follows, but not by this term: its instance is forall x3, R (g x x2) x3"),
 ("rename-own-unused-name", "lk full", ["declare ax : (forall e:N, forall a,a2:N, R [a] [e])."], "theorem",
  "forall a:N, forall a2,a2:N, R [a2] [a]", r"\a:N.;:k:forall a2,a2:N,R a2 a.<ax:forall e:N,forall a,a2:N,R a e:a*k>", "accepted strict",
  "amendment 8: the variant a2 is the node's own unused name"),
 ("several-names-capture", "lk full", ["declare ax : (forall z:N, R [z] [z])."], "theorem",
  "forall a,x:N, R [a] [x]", r"\x:N.\y:N.;:k:R x y.<ax:forall z:N,R z z:y*k>", "refused Not_trivial",
  "D-16: Fellowship's goal after the first step would be forall x, R x x"),
 ("several-names-capture-same-variable", "lk full", ["declare ax : (forall z:N, R [z] [z])."], "theorem",
  "forall a,x:N, R [a] [x]", r"\x:N.\x:N.;:k:R x x.<ax:forall z:N,R z z:x*k>", "refused Name_clash",
  "the wrong proof Fellowship accepts (D-16)"),
 ("witness-renames-inner-binder", "lk full", ["declare ax : (forall a:N, forall b:N, R [a] [b])."], "theorem",
  "forall y:N, exists x:N, forall y:N, R [x] [y]", r"\y:N.(y,\z:N.;:k:R y z.<ax:forall a:N,forall b:N,R a b:y*z*k>)", "accepted strict",
  "the witness y is a name bound again in the body: the instance is forall y2, R y y2"),
 ("witness-captured-claim", "lk full", ["declare ax : (forall z:N, R [z] [z])."], "theorem",
  "forall y:N, exists x:N, forall y:N, R [x] [y]", r"\y:N.(y,\z:N.;:k:R y z.<ax:forall z:N,R z z:z*k>)", "refused Not_trivial",
  "with capture the goal would be forall y, R y y; the statement does not follow"),
 ("witness-captured-annotation", "lk full", ["declare ax : (forall z:N, R [z] [z])."], "theorem",
  "forall y:N, exists x:N, forall y:N, R [x] [y]", r"\y:N.(y,\z:N.;:k:R z z.<ax:forall z:N,R z z:z*k>)", "refused ?",
  "the annotation claims the captured goal"),
 ("function-witness-renames", "lk full", ["declare ax : (forall h:N->N, forall x:N, P [h x])."], "theorem",
  "forall x:N, forall x2:N, P [g x x2]", r"\x:N.;:k:forall x2:N,P (g x x2).<ax:forall h:N->N,forall x:N,P (h x):(g x)*k>", "accepted strict",
  "a witness of function sort, g x, with x bound again in the body"),
 ("function-witness-captured-claim", "lk full", ["declare ax : (forall h:N->N, forall x:N, P [h x])."], "theorem",
  "forall x:N, forall y:N, P [g y y]", r"\x:N.;:k:forall y:N,P (g y y).<ax:forall h:N->N,forall x:N,P (h x):(g x)*k>", "refused Not_trivial",
  "the captured reading forall x, P (g x x)"),
 ("inner-binder-of-same-name", "lk full", ["declare ax : (forall x:N, (P [x] -> forall x:N, Q [x])).", "declare axp : (P [c])."], "theorem",
  "forall x:N, Q [x]", r";:k:forall x:N,Q x.<ax:forall x:N,(P x->forall x:N,Q x):c*axp*k>", "accepted strict",
  "the substitution stops at the inner quantifier over x"),
 ("inner-binder-substituted-claim", "lk full", ["declare ax : (forall x:N, (P [x] -> forall x:N, Q [x])).", "declare axp : (P [c])."], "theorem",
  "Q [c]", r";:k:Q c.<ax:forall x:N,(P x->forall x:N,Q x):c*axp*k>", "refused Not_trivial",
  "claims that the inner x was replaced too"),
 ("nested-same-name-instances", "lk full", ["declare ax : (forall x:N, forall x:N, R [x] [x])."], "theorem",
  "R [d] [d]", r";:k:R d d.<ax:forall x:N,forall x:N,R x x:c*d*k>", "accepted strict", "the first instance replaces nothing"),
 ("nested-same-name-wrong", "lk full", ["declare ax : (forall x:N, forall x:N, R [x] [x])."], "theorem",
  "R [c] [d]", r";:k:R c d.<ax:forall x:N,forall x:N,R x x:c*d*k>", "refused Not_trivial", ""),
 ("several-names-order", "lk full", ["declare ax : (forall x,y:N, R [x] [y])."], "theorem",
  "R [c] [d]", r";:k:R c d.<ax:forall x,y:N,R x y:c*d*k>", "accepted strict", ""),
 ("several-names-order-swapped", "lk full", ["declare ax : (forall x,y:N, R [x] [y])."], "theorem",
  "R [d] [c]", r";:k:R d c.<ax:forall x,y:N,R x y:c*d*k>", "refused Not_trivial", ""),
 ("exists-several-names", "lj minimal", ["declare ax : (R [c] [d])."], "theorem",
  "exists x,y:N, R [x] [y]", r"(c,(d,ax))", "accepted strict", ""),
 ("exists-several-names-swapped", "lj minimal", ["declare ax : (R [c] [d])."], "theorem",
  "exists x,y:N, R [x] [y]", r"(d,(c,ax))", "refused Not_trivial", ""),
 ("predicate-variable-instance", "lk full", ["declare ax : (forall x:bool, x)."], "theorem",
  "A", r";:k:A.<ax:forall x:bool,x:A*k>", "refused Predicate_variable", "D-07: Fellowship ends the process"),
 # --- fresh-variable conditions
 ("variable-in-a-hypothesis", "lk full", [], "theorem",
  "forall y:N, (P [y] -> forall z:N, P [z])", r"\y:N.\h:P y.\y:N.h", "refused Name_clash", "the classic wrong generalisation"),
 ("variable-in-a-hypothesis-renamed", "lk full", [], "theorem",
  "forall y:N, (P [y] -> forall z:N, P [z])", r"\y:N.\h:P y.\w:N.h", "refused Not_trivial", ""),
 ("variable-named-as-constant", "lk full", [], "theorem",
  "forall x:N, (P [x] -> P [x])", r"\c:N.\h:P c.h", "refused Name_clash", ""),
 ("variable-named-as-hypothesis", "lk full", [], "theorem",
  "A -> forall x:N, (P [x] -> P [x])", r"\h:A.\h:N.\p:P h.p", "refused Name_clash", ""),
 ("variable-named-as-conclusion", "lk full", [], "theorem",
  "A -> forall x:N, (P [x] -> P [x])", r"\h:A.;:k:forall x:N,(P x->P x).<\k:N.\p:P k.p:forall x:N,(P x->P x):k>", "refused Name_clash", ""),
 ("variable-named-as-root-wrapper", "lk full", [], "theorem",
  "forall x:N, (P [x] -> P [x])", r";:k:forall x:N,(P x->P x).<\k:N.\p:P k.p:forall x:N,(P x->P x):k>", "accepted strict",
  "the caller's root wrapper is peeled first (SPEC F.5), so k is free for the variable"),
 ("hypothesis-named-as-variable", "lk full", [], "theorem",
  "forall x:N, (P [x] -> P [x])", r"\x:N.\x:P x.x", "refused Name_clash", ""),
 ("affine-variable", "lk full", [], "theorem",
  "forall x:N, (A -> A)", r"\_:N.\h:A.h", "refused Affine_first_order_binder", "D-15"),
 ("two-witnesses-one-variable", "lk full", [], "theorem",
  "(exists x:N, P [x]) -> ((exists x:N, (P [x] -> false)) -> false)",
  r"\a:exists x:N,P x.\b:exists x:N,(P x->false).;:k:false.<a:exists x:N,P x:(w:N).;:'p:P w.<b:exists x:N,(P x->false):(w:N).;:'n:P w->false.<n:P w->false:p*k>>>", "refused Name_clash",
  "both existentials opened with the same variable"),
 ("two-witnesses-two-variables", "lk full", [], "theorem",
  "(exists x:N, P [x]) -> ((exists x:N, (P [x] -> false)) -> false)",
  r"\a:exists x:N,P x.\b:exists x:N,(P x->false).;:k:false.<a:exists x:N,P x:(w:N).;:'p:P w.<b:exists x:N,(P x->false):(v:N).;:'n:P v->false.<n:P v->false:p*k>>>", "refused Not_trivial", ""),
 ("two-variables-in-scope", "lk full", [], "theorem",
  "(exists x:N, P [x]) -> ((exists x:N, Q [x]) -> ((forall x:N, (P [x] -> A)) -> A))",
  r"\a:exists x:N,P x.\b:exists x:N,Q x.\i:forall x:N,(P x->A).;:k:A.<b:exists x:N,Q x:(w:N).;:'q:Q w.<a:exists x:N,P x:(v:N).;:'p:P v.<i:forall x:N,(P x->A):v*p*k>>>", "accepted strict",
  "two variables in scope, the instance at the inner one"),
 ("variable-reused-in-a-sibling-scope", "lk full", [], "theorem",
  "(exists x:N, P [x]) -> (((forall x:N, (P [x] -> P [x])) -> A) -> A)",
  r"\a:exists x:N,P x.\i:(forall x:N,(P x->P x))->A.;:k:A.<i:(forall x:N,(P x->P x))->A:(\w:N.\p:P w.p)*;:'r:A.<a:exists x:N,P x:(w:N).;:'q:P w.<r:A:k>>>", "accepted strict",
  "w is bound twice, in two scopes beside each other"),
 ("variable-used-after-its-scope", "lk full", ["declare S2 : M -> bool."], "theorem",
  "(forall x:M, S2 [x]) -> exists y:M, S2 [y]",
  r"\h:forall x:M,S2 x.;:k:exists y:M,S2 y.<\w:M.;:j:S2 w.<h:forall x:M,S2 x:w*j>:forall x:M,S2 x:w*;:'p:S2 w.<(w,p):exists y:M,S2 y:k>>", "refused Undefined",
  "the witness w is a variable whose scope has ended; no term of sort M exists (Vampire's Theorem is TFF's non-empty sorts)"),
 # --- classical and intuitionistic
 ("drinker-lk", "lk full", [], "theorem", "exists x:N, (P [x] -> forall y:N, P [y])",
  rf";:k:{DR}.<(c,\p:P c.\y:N.;:j:P y.<(y,\q:P y.\z:N.;:_:P z.<q:P y:j>):{DR}:k>):{DR}:k>", "accepted strict", "the drinker statement"),
 ("drinker-lj", "lj full", [], "theorem", "exists x:N, (P [x] -> forall y:N, P [y])",
  rf";:k:{DR}.<(c,\p:P c.\y:N.;:j:P y.<(y,\q:P y.\z:N.;:_:P z.<q:P y:j>):{DR}:k>):{DR}:k>", "refused Hyp_ccl_match", "the same term in lj"),
 # --- the closing
 ("closing-names-taken", "lk full", ["declare site_1 : (B).", "declare k_site_1 : N."], "theorem",
  "B -> A", r"\x_site_1:B.?1", "accepted", "the names the closing would choose are taken",
  ["site 1 obligation right : hyps x_site_1:B ; ccls  ; vars  ; A"]),
 ("closing-site-under-variables", "lk full", [], "antitheorem",
  "exists x:N, (P [x] - Q [x])", r"(w:N).\k:Q w.1?", "accepted", "a site on the left under a variable, a conclusion in scope",
  ["site 1 obligation left : hyps  ; ccls k:Q w ; vars w:N ; P w"]),
 ("closing-denial-and-conclusion-lj", "lj full", ["deny dn : (A)."], "theorem",
  "A -> B", r"\h:A.;:dn:B.<;:j:B.<h:A:dn>:B:dn>", "accepted strict", "the inner dn is the denial (lj drops the conclusion), the outer the conclusion"),
 ("closing-denial-and-conclusion-lk", "lk full", ["deny dn : (A)."], "theorem",
  "A -> B", r"\h:A.;:dn:B.<;:j:B.<h:A:dn>:B:dn>", "refused Not_trivial", "in lk the conclusion dn : B is visible"),
]
def vampire(p):
    r = subprocess.run(["vampire", "--mode", "casc", "-t", "10", str(p)], capture_output=True, text=True, timeout=60)
    m = re.search(r"SZS status (\w+)", r.stdout + r.stderr); return m.group(1) if m else "no status"
print("| Certificate | Expected | Kernel | Closing | Fellowship and Rocq | Vampire |\n|---|---|---|---|---|---|")
bad = 0
for name, logic, extra, kind, stmt, term, verdict, note, *sites in C:
    side = "proof" if kind == "theorem" else "refutation"
    lines = ["aida-certificate 1", f"id {name}"] + ([f"# {note}"] if note else []) + [f"logic {logic}", *D, *extra,
             f"statement {kind} t : ({stmt}).", f"side {side}", "term-origin caller", f"term {term}", f"verdict {verdict}", *(sites[0] if sites else []), ""]
    cert = out / f"{name}.cert"; cert.write_text("\n".join(lines))
    r = subprocess.run([kernel, "check", str(cert)], capture_output=True, text=True)
    got = (r.stdout + r.stderr).strip().splitlines()[-1].split(".cert: ")[-1] if (r.stdout + r.stderr).strip() else "?"
    ok = r.returncode == 0
    bad += not ok
    closing = rocq = vamp = "—"
    if ok and verdict.startswith("accepted"):
        t = triple_check.check_one(kernel, fsp, cert, work, 10)
        closing, rocq, vamp = t.get("closing", "—"), t.get("rocq", "—"), t.get("vampire", "—")
        if t.get("rocq_error"): rocq += " (" + t["rocq_error"][:80] + ")"
    elif ok:
        # does the statement follow at all?  (the term is not looked at)
        probe = work / f"{name}.stmt.cert"
        probe.write_text("\n".join(l for l in lines if not l.startswith(("term", "verdict", "site "))) + f"term {'?1' if side == 'proof' else '1?'}\nverdict accepted open\n")
        p = subprocess.run([kernel, "tptp", str(probe)], capture_output=True, text=True)
        if p.returncode == 0:
            (work / f"{name}.stmt.p").write_text(p.stdout); vamp = "statement: " + vampire(work / f"{name}.stmt.p")
        else:
            vamp = "statement: not first-order"
    print(f"| `{name}` | {verdict} | {got}{'' if ok else ' **UNEXPECTED**'} | {closing} | {rocq} | {vamp} |", flush=True)
print(f"\n{len(C)} certificates, {bad} not as expected")
