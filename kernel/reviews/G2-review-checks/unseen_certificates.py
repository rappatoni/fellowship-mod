import pathlib
out = pathlib.Path("certs")
C = []
def cert(id, logic, decls, stmt, side, term, verdict, extra=()):
    lines = ["aida-certificate 1", f"id {id}", f"logic {logic}", *decls, f"statement {stmt}", f"side {side}", f"term {term}", f"verdict {verdict}", *extra]
    (out / f"{id}.cert").write_text("\n".join(lines) + "\n")
AB = ["declare A, B : bool."]
for lg, v in (("lj full", "refused Hyp_ccl_match"), ("lk full", "accepted strict")):
    cert(f"colam-outer-{lg[:2]}", lg, AB, r"theorem t : ((A - B) -> A).", "proof", r"\h:A-B.;:k:A.<h:A-B:\x:B.k>", v)
    cert(f"mutilde-term-outer-{lg[:2]}", lg, AB, r"theorem t : (A -> A).", "proof", r"\h:A.;:k:A.<h:A:;:'x:A.<;:j:A.<x:A:k>:A:k>>", v)
cert("colam-own", "lj full", AB, r"antitheorem t : (B - B).", "refutation", r"\x:B.x", "accepted strict")
SUB = AB + ["declare a : (A).", "deny d : (B)."]
cert("sub-denial-axiom", "lj full", SUB, r"theorem t : (A - B).", "proof", r"d*a", "accepted strict")
cert("sub-swapped", "lj full", SUB, r"theorem t : (A - B).", "proof", r"a*d", "refused Hyp_ccl_match")
NP = ["declare N : type.", "declare P : N -> bool."]
E = r"theorem t : ((exists x:N, P [x]) -> forall y:N, P [y])."
cert("eigen-escape", "lk full", NP, E, "proof", r"\h:exists x:N,P x.\y:N.;:k:P y.<h:exists x:N,P x:(z:N).k>", "refused Not_trivial")
cert("eigen-clash", "lk full", NP, E, "proof", r"\h:exists x:N,P x.\y:N.;:k:P y.<h:exists x:N,P x:(y:N).k>", "refused Name_clash")
NR = ["declare N : type.", "declare R : N -> N -> bool."]
cert("witness-out-of-scope", "lk full", NR, r"theorem t : (exists x:N, forall y:N, R [x] [y] -> R [x] [y]).", "proof", r"(y,\y:N.\h:R y y.h)", "refused Undefined")
AX = NR + ["declare ax : (forall x:N, exists y:N, R [x] [y])."]
T9 = r"theorem t : (forall y:N, exists z:N, R [y] [z])."
for lg in ("lk full", "lj full"):
    cert(f"renaming-{lg[:2]}", lg, AX, T9, "proof", r"\y:N.;:k:exists z:N,R y z.<ax:forall x:N,exists y:N,R x y:y*(w:N).;:'h:R y w.<(w,h):exists z:N,R y z:k>>", "accepted strict")
cert("renaming-wrong-annotation", "lk full", AX, T9, "proof", r"\y:N.;:k:exists z:N,R y z.<ax:forall x:N,exists y:N,R x y:y*(w:N).;:'h:R w y.<(w,h):exists z:N,R y z:k>>", "refused AnnotationMismatch")
cert("renaming-capture-claim", "lk full", AX, r"theorem t : (forall y:N, R [y] [y]).", "proof", r"\y:N.;:k:R y y.<ax:forall x:N,exists y:N,R x y:y*(y2:N).k>", "refused Not_trivial")
PA = NP + ["declare ax : (forall y:N, P [y])."]
cert("predicate-alias", "lk full", PA, r"theorem bad : (forall P:N->bool, forall y:N, P [y]).", "proof", r"\Q:N->bool.ax", "refused ?")
cert("bool-alias", "lk full", ["declare N : type.", "declare p : bool.", "declare ax : (p)."], r"theorem bad : (forall p:bool, forall y:N, p).", "proof", r"\q:bool.\y:N.ax", "refused ?")
cert("repeated-name", "lk full", NP + ["declare ax : (forall x:N, P [x])."], r"theorem t : (forall x,x:N, P [x]).", "proof", r"\y:N.ax", "accepted strict")
cert("referent-not-strict", "lk full", NP, r"theorem t : [?x:N] (P [?x] -> P [?x]).", "proof", r"\h:P ?x.h", "accepted")
T15 = r"theorem t : ((forall x:N, P [x]) -> forall y:N, P [y])."
cert("scope-ok", "lk full", NP, T15, "proof", r"\h:forall x:N,P x.;:k:forall y:N,P y.<\y:N.;:j:P y.<h:forall x:N,P x:y*j>:forall y:N,P y:k>", "accepted strict")
cert("formula-out-of-scope", "lk full", NP, T15, "proof", r"\h:forall x:N,P x.;:k:forall y:N,P y.<?1:P y:2?>", "refused Undefined")
cert("underscore-theorem", "lk full", ["declare A : bool.", "declare _ : (A)."], r"theorem t : (A).", "proof", r"_", "accepted strict")
cert("underscore-declared", "lk full", ["declare A, _ : bool.", "declare _ : (A)."], r"theorem t : (A).", "proof", r"_", "refused Affine_in_context_bug")
TH = AB + ["declare ax : (A)."]
cert("hidden-theorem", "lk full", TH, r"theorem t : (B -> A).", "proof", r"\ax:B.ax", "refused Not_trivial")
cert("affine-keeps-theorem", "lk full", TH, r"theorem t : (B -> A).", "proof", r"\_:B.ax", "accepted strict")
cert("variable-named-as-theorem", "lk full", TH + ["declare N : type."], r"theorem t : (forall x:N, A).", "proof", r"\ax:N.ax", "accepted strict")
cert("binder-named-as-sort", "lk full", TH + ["declare N : type."], r"theorem t : (A -> A).", "proof", r"\N:A.N", "refused Name_clash")
cert("negation-spellings", "lj full", AB, r"theorem t : (~A -> ~A).", "proof", r"\h:A->false.h", "accepted strict")
cert("negation-annotation", "lj full", AB, r"theorem t : ((A -> false) -> ~A).", "proof", r"\h:~A.h", "accepted strict")
cert("pair-against-forall", "lk full", NP + ["declare c : N."], r"theorem t : (forall x:N, P [x]).", "proof", r"(c,?1)", "refused ConstructorMismatch")
cert("true-against-false", "lk full", AB, r"theorem t : (false).", "proof", r"_T_", "refused ConstructorMismatch")
cert("false-against-true", "lk full", AB, r"antitheorem t : (true).", "refutation", r"_F_", "refused ConstructorMismatch")
for lg, v in (("lj full", "accepted strict"), ("lj minimal", "refused Minimal_undef at 2")):
    cert(f"anti-{lg[3:]}", lg, AB + ["declare a : (A)."], r"antitheorem t : (A -> false).", "refutation", r"a*_F_", v)
F = NP + ["declare c : N.", "declare f : N -> N.", "declare M : type.", "declare m : M."]
EX = r"theorem t : (exists x:N, P [x])."
cert("witness-function", "lk full", F, EX, "proof", r"(f,?1)", "refused Type_mismatch")
cert("witness-not-a-function", "lk full", F, EX, "proof", r"(c c,?1)", "refused Not_a_fun")
cert("witness-other-sort", "lk full", F, EX, "proof", r"(m,?1)", "refused Type_mismatch")
cert("witness-applied", "lk full", F, EX, "proof", r"(f (f c),?1)", "accepted", [r"site 1 obligation right : hyps  ; ccls  ; vars  ; P (f (f c))"])
cert("binder-sort", "lk full", F, r"theorem t : (forall x:N, P [x]).", "proof", r"\x:M.?1", "refused AnnotationMismatch")
cert("self-witness", "lk full", F, r"theorem t : (forall x:N, exists y:N, (P [y] -> P [f x])).", "proof", r"\x:N.(f x,\h:P (f x).h)", "accepted strict")
