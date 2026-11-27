"""The corpus of the Tableau Machine difference tests (tests/tm, tasks.org
aida-tm-difference-tests).

Two parts:
- the 43 cases of 2026-11-25 (LBS notes, GLIF's repository, the course),
  unsorted and with pronouns written as existentials, as both implementations
  take them: the self-test that the course and GLIF agree where both apply;
- sorted cases with pronouns (``pron``) and indefinites (``ind``), each also
  generated into an AIDA document (``aida=True``): the documents of the
  candidate-order table and the Pedro table of
  aida-referents-candidate-order, the accessibility document of
  2026-11-25, and knowledge strict and presumed.

The formula language is described in tmlib.py.
"""

from tmlib import Case

CASES = []

#: cases that take minutes or never finish (2026-11-25): Fido with world
#: knowledge (the course 247 s, GLIF no model in 10 minutes) and the natural
#: numbers (neither finishes)
SLOW = {"N-5.2.2-fido-wk", "N-7.4.2"}


def case(cid, source, sentences, expect=None, ask=None, who=None, note="", **kw):
    CASES.append(Case(id=cid, source=source, sentences=sentences, expect=expect, ask=ask,
                      who=who, note=note, slow=cid in SLOW, **kw))


# ---------------------------------------------------------------- LBS notes
case("N-5.2.2", "Notes Ex. 5.2.2: Peter snores (only sleeping people snore)",
     ["(all x (imp (p snores x) (p sleeps x)))", "(p snores peter)"],
     expect=[{"(p snores peter)", "(p sleeps peter)"}])
case("N-5.2.3", "Notes Ex. 5.2.3: Peter sleeps. John walks. He snores.",
     ["(p sleeps peter)", "(p walks john)", "(ex x (p snores x))"],
     expect=[{"(p sleeps peter)", "(p walks john)", "(p snores peter)"},
             {"(p sleeps peter)", "(p walks john)", "(p snores john)"}],
     note="The notes' pronoun is a free variable (TVpAna); here an existential, as GLIF writes pronouns.")
TWEETY_WK = ["(all x (imp (p bird x) (or (p flies x) (p penguin x))))",
             "(all x (imp (p penguin x) (not (p flies x))))"]
case("N-5.2.4a", "Notes Ex. 5.2.4: Tweety is a bird. Does Tweety fly?",
     TWEETY_WK + ["(p bird tweety)"],
     expect=[{"(p bird tweety)", "(p flies tweety)"}, {"(p bird tweety)", "(p penguin tweety)"}],
     ask="(p flies tweety)")
case("N-5.2.4b", "Notes Ex. 5.2.4: Tweety is an eagle. Does Tweety fly?",
     ["(all x (imp (p bird x) (or (p flies x) (p penguin x))))",
      "(all x (imp (p eagle x) (p bird x)))",
      "(all x (imp (p penguin x) (not (p eagle x))))",
      "(all x (imp (p penguin x) (not (p flies x))))",
      "(p eagle tweety)"],
     expect=[{"(p eagle tweety)", "(p bird tweety)", "(p flies tweety)"}],
     ask="(p flies tweety)")
case("N-5.2.2-fido", "Notes 5.2.2 case study: Peter loves Fido. He bites him. (no world knowledge)",
     ["(p l p f)", "(ex x (ex y (p b x y)))"],
     expect=[{"(p l p f)", "(p b p p)"}, {"(p l p f)", "(p b p f)"},
             {"(p l p f)", "(p b f p)"}, {"(p l p f)", "(p b f f)"}],
     note="Pronouns as existentials, as GLIF's test7 writes them.")
case("N-5.2.2-fido-wk", "Notes 5.2.2: ... with 'nobody bites himself, humans do not bite dogs'",
     ["(p d f)", "(p m p)", "(all x (not (p b x x)))",
      "(all x (all y (imp (and (p d x) (p m y)) (not (p b y x)))))",
      "(p l p f)", "(ex x (ex y (p b x y)))"],
     expect=[{"(p d f)", "(p m p)", "(p l p f)", "(p b f p)"}])
case("N-5.2.3-mary", "Notes 5.2.3: Peter loves Mary. She loves him. (pronouns without gender)",
     ["(p loves peter mary)", "(ex x (ex y (p loves x y)))"],
     expect=[{"(p loves peter mary)", "(p loves peter peter)"}, {"(p loves peter mary)"},
             {"(p loves peter mary)", "(p loves mary peter)"}, {"(p loves peter mary)", "(p loves mary mary)"}])
case("N-5.2.3-mary-g", "Notes 5.2.3: Peter loves Mary. She loves him. (gender attached as GLIF does)",
     ["(all x (imp (p female x) (not (p male x))))", "(p male peter)", "(p female mary)",
      "(p loves peter mary)", "(ex x (and (p female x) (ex y (and (p male y) (p loves x y)))))"],
     expect=[{"(p male peter)", "(p female mary)", "(p loves peter mary)", "(p loves mary peter)"}],
     note="The notes propose masc/fem predicates; GLIF's sem.mmt attaches them to he/she.")
case("N-5.3.1", "Notes Ex. 5.3.1: loves(mary,bill) or loves(john,mary); not loves(john,mary)",
     ["(or (p loves mary bill) (p loves john mary))", "(not (p loves john mary))"],
     expect=[{"(p loves mary bill)"}])
R1 = "(and (p loves peter mary) (or (p sleeps mary) (p snores peter)))"
R2 = "(or (and (p loves peter mary) (p sleeps mary)) (p snores peter))"
case("N-5.3.14-r1", "Notes Ex. 5.3.14, reading 1", [R1],
     expect=[{"(p loves peter mary)", "(p sleeps mary)"}, {"(p loves peter mary)", "(p snores peter)"}])
case("N-5.3.14-r2", "Notes Ex. 5.3.14, reading 2", [R2],
     expect=[{"(p loves peter mary)", "(p sleeps mary)"}, {"(p snores peter)"}])
case("N-5.3.15-r1", "Notes Ex. 5.3.15: reading 1 + Peter does not love Mary", [R1, "(not (p loves peter mary))"],
     expect=[])
case("N-5.3.15-r2", "Notes Ex. 5.3.15: reading 2 + Peter does not love Mary", [R2, "(not (p loves peter mary))"],
     expect=[{"(p snores peter)"}])
case("N-7.4.3", "Notes Ex. 7.4.3 / 9.2.5: Peter is a man. No man walks.",
     ["(p man peter)", "(not (ex x (and (p man x) (p walks x))))"],
     expect=[{"(p man peter)"}])
case("N-7.4.4", "Notes Ex. 7.4.4 / 9.2.6: A man sleeps. He snores.",
     ["(ex x (and (p man x) (p sleeps x)))", "(ex y (and (p man y) (p snores y)))"],
     expect=[{"(p man c1)", "(p sleeps c1)", "(p snores c1)"},
             {"(p man c1)", "(p sleeps c1)", "(p man c2)", "(p snores c2)"}],
     note="minimal and deictic reading")
case("N-7.4.2", "Notes Ex. 7.4.2: natural numbers (infinite models only)",
     ["(all x (not (p gt x x)))",
      "(all x (all y (all z (imp (and (p gt x y) (p gt y z)) (p gt x z)))))",
      "(p n zero)", "(all x (imp (p n x) (ex y (and (p n y) (p gt y x)))))"],
     expect=[],
     note="The notes' '...' completed by transitivity, so that no finite model exists.")
case("N-7.4.5-nowk", "Notes 7.4.5: Mary is married to Jeff. Her husband is not in town. (branch without world knowledge)",
     ["(p married mary jeff)",
      "(ex z (ex w (and (p male z) (and (p female w) (and (p husband z w) (not (p intown z)))))))"],
     note="Sorts written as predicates (notes Def. 5.2.5).")
case("N-7.4.5", "Notes Ex. 7.4.5: ... with world knowledge (needs equality)",
     ["(p married mary jeff)", "(p female mary)", "(p male jeff)",
      "(all x (all y (imp (and (p female x) (and (p male y) (p married x y))) "
      "(and (p husband y x) (all z (imp (p husband z x) (eq z y)))))))",
      "(ex z (ex w (and (p male z) (and (p female w) (and (p husband z w) (not (p intown z)))))))"],
     expect=[{"(p married mary jeff)", "(p female mary)", "(p male jeff)", "(p husband jeff mary)"}])
case("N-7.4.6-drive", "Notes 7.4.2 (RM iota): Mary owned a lousy computer. The hard drive crashed.",
     ["(all x (imp (p computer x) (ex y (and (p harddrive y) (p partof y x)))))",
      "(ex x (and (p computer x) (and (p lousy x) (p own mary x))))",
      "(p crashes (the x (p harddrive x)))"])
case("N-7.4.6-dog", "Notes (7.1): The dog barks, with two dogs Fido and Chester",
     ["(p dog fido)", "(p dog chester)", "(p bark (the x (p dog x)))"],
     expect=[], note="Closed only under the unique name assumption (notes 7.4.3).")
case("N-7.4.10", "Notes Ex. 7.4.10: who was the murderer? (needs equality)",
     ["(all z (imp (p observes tony z) (or (eq z bill) (eq z bob))))",
      "(p observes tony bill)", "(p observes tony bob)", "(ex m (and (p observes tony m) (p blackhair m)))",
      "(not (p blackhair bill))", "(p blackhair bob)"],
     note="The notes' murderer is a constant without unique name; here a witness of an existential.")

# ---------------------------------------------------------------- GLIF repo
case("G-test1", "GLIF test.elpi test1: a => b", ["(imp (p a) (p b))"])
case("G-test2", "GLIF test.elpi test2: not exists x. happy x and a", ["(not (ex x (and (p happy x) (p a))))"])
case("G-test4", "GLIF test.elpi test4: not forall x. happy x or sad x", ["(not (all x (or (p happy x) (p sad x))))"])
case("G-test6", "GLIF test.elpi test6: happy john; exists x. happy x and sad x",
     ["(p happy john)", "(ex x (and (p happy x) (p sad x)))"])
case("G-test7", "GLIF test.elpi test7: Peter has a dog. He bites him.",
     ["(ex x (and (p dog x) (p own peter x)))", "(ex x (ex y (p bite x y)))"])
case("G-test8", "GLIF test.elpi test8: Nobody bites himself. Peter has a dog. Peter is not a dog. He bites him.",
     ["(all x (not (p bite x x)))", "(ex x (and (p dog x) (p own peter x)))", "(not (p dog peter))",
      "(ex x (ex y (p bite x y)))"])
GLIF_BG = ["(all x (imp (p female x) (not (p male x))))", "(p male john)", "(p female mary)"]
HE_LOVES_HER = "(ex n (and (p male n) (ex r (and (p female r) (p love n r)))))"
case("G-readme", "GLIF README run: John talks to Mary. Sasha is sad. He loves her. Sasha is a woman. John doesn't love Sasha.",
     GLIF_BG + ["(p talkto john mary)", "(p sad sasha)", HE_LOVES_HER, "(p female sasha)", "(not (p love john sasha))"],
     note="Background knowledge from run.py; formulas as printed in the README run.")
case("G-readme-he", "GLIF README run, first three sentences: ... He loves her.",
     GLIF_BG + ["(p talkto john mary)", "(p sad sasha)", HE_LOVES_HER])
case("G-ex-happy", "GLIF README/notebook: John is happy and Mary is happy",
     ["(and (p happy john) (p happy mary))"])
case("G-ex-heloves", "GLIF README/notebook: he loves her (alone)", [HE_LOVES_HER])
case("G-ex-man", "GLIF notebook: John is a man", ["(p male john)"])
case("G-ex-talks", "GLIF notebook: he talks to Mary", ["(ex n (and (p male n) (p talkto n mary)))"])

# ---------------------------------------------------------------- course (instructors repo)
# Formulas as the course's own semantic construction (t/S) produces them; note poison(object, subject).
C = {
    "ethel_laughs": "(p laugh ethel)",
    "ethel_poisons_the_cake": "(p poison (the x0 (p cake x0)) ethel)",
    "every_happy_dog_laughs": "(all x0 (imp (and (p dog x0) (p happy x0)) (p laugh x0)))",
    "ethel_and_peter_laugh": "(and (p laugh ethel) (p laugh peter))",
    "ethel_laughs_and_ethel_poisons_peter": "(and (p laugh ethel) (p poison peter ethel))",
    "every_happy_dog_screams": "(all x0 (imp (and (p dog x0) (p happy x0)) (p scream x0)))",
    "every_dog_poisons_some_cake": "(all x0 (imp (p dog x0) (ex x1 (and (p cake x1) (p poison x1 x0)))))",
    "the_dog_screams": "(p scream (the x0 (p dog x0)))",
    "some_dog_laughs": "(ex x0 (and (p dog x0) (p laugh x0)))",
}
case("C-who", "Course test_answer: Ethel and Peter laugh. Who laughs?", [C["ethel_and_peter_laugh"]],
     who=("q", "(p laugh q)"))
case("C-m1", "Course show_models: Ethel laughs and Ethel poisons Peter. Every happy dog laughs.",
     [C["ethel_laughs_and_ethel_poisons_peter"], C["every_happy_dog_laughs"]])
case("C-m2", "Course show_models: Ethel laughs and Ethel poisons Peter.", [C["ethel_laughs_and_ethel_poisons_peter"]])
case("C-m3", "Course show_models: Ethel laughs. Every happy dog screams.", [C["ethel_laughs"], C["every_happy_dog_screams"]])
case("C-m4", "Course show_models (active test): Ethel laughs. Every dog poisons some cake.",
     [C["ethel_laughs"], C["every_dog_poisons_some_cake"]])
case("C-m5", "Course show_models: Ethel laughs. The dog screams.", [C["ethel_laughs"], C["the_dog_screams"]])
case("C-m6", "Course show_models: Some dog laughs. The dog screams.", [C["some_dog_laughs"], C["the_dog_screams"]])
case("C-t1", "Course test_transl: Ethel laughs", [C["ethel_laughs"]])
case("C-t2", "Course test_transl: Ethel poisons the cake", [C["ethel_poisons_the_cake"]])
case("C-t3", "Course test_transl: every happy dog laughs", [C["every_happy_dog_laughs"]])


# ---------------------------------------------------------------- referents (sorted; also AIDA)
# One sort, iota.  "+ c" in a source marks a declared name.  Each pronoun or
# indefinite is one argument of the AIDA document; its readings are compared.
IOTA = "iota"


def rcase(cid, source, sentences, decls=(), strict=(), note=""):
    case(cid, source, sentences, decls={n: IOTA for n in decls}, strict=set(strict),
         note=note, aida=True)


# The table of aida-referents-candidate-order (2026-11-25).
rcase("R-plumber-knight", "A plumber walks. A knight walks. He whistles.",
      ["(ind a x iota (and (p plumber x) (p walks x)))",
       "(ind b x iota (and (p knight x) (p walks x)))",
       "(pron he x iota (p whistles x))"])
rcase("R-knight-plumber", "A knight walks. A plumber walks. He whistles.",
      ["(ind a x iota (and (p knight x) (p walks x)))",
       "(ind b x iota (and (p plumber x) (p walks x)))",
       "(pron he x iota (p whistles x))"])
rcase("R-he-a-man", "He was surprised. A man came in. (cataphora, an indefinite)",
      ["(pron he x iota (p surprised x))",
       "(ind a x iota (and (p man x) (p camein x)))"])
rcase("R-he-peter", "He was surprised. Peter walks. (cataphora, a name)",
      ["(pron he x iota (p surprised x))", "(p walks peter)"], decls=["peter"])
rcase("R-john-he-peter", "John walks. He whistles. Peter walks.",
      ["(p walks john)", "(pron he x iota (p whistles x))", "(p walks peter)"],
      decls=["john", "peter"])
rcase("R-john-he-peter-whistles", "John walks. He whistles. Peter whistles.",
      ["(p walks john)", "(pron he x iota (p whistles x))", "(p whistles peter)"],
      decls=["john", "peter"])
rcase("R-unmentioned", "(John, Peter declared) Peter whistles. He whistles.",
      ["(p whistles peter)", "(pron he x iota (p whistles x))"], decls=["john", "peter"])
rcase("R-man-he-peter", "A man came in. He whistles. Peter walks.",
      ["(ind a x iota (and (p man x) (p camein x)))", "(pron he x iota (p whistles x))",
       "(p walks peter)"], decls=["peter"])
rcase("R-sasha", "John talks to Mary. Sasha is sad. He loves her. (no gender)",
      ["(p talks john mary)", "(p sad sasha)",
       "(pron he x iota (pron her y iota (p loves x y)))"], decls=["john", "mary", "sasha"])

# The Pedro table (open question 3 of aida-referents-candidate-order; decided
# 2026-11-26: the indefinite's whole statement must be argued of the
# candidate).
rcase("P-man-he", "Pedro is a man. He walks.",
      ["(p man pedro)", "(pron he x iota (p walks x))"], decls=["pedro"])
rcase("P-man-a-man", "Pedro is a man. A man.",
      ["(p man pedro)", "(ind a x iota (p man x))"], decls=["pedro"])
rcase("P-man-a-man-walks", "Pedro is a man. A man walks.",
      ["(p man pedro)", "(ind a x iota (and (p man x) (p walks x)))"], decls=["pedro"])
rcase("P-man-walks-a-man-walks", "Pedro is a man. Pedro walks. A man walks.",
      ["(p man pedro)", "(p walks pedro)", "(ind a x iota (and (p man x) (p walks x)))"],
      decls=["pedro"])
rcase("P-both-a-man-walks", "Pedro is a man and walks. A man walks.",
      ["(and (p man pedro) (p walks pedro))", "(ind a x iota (and (p man x) (p walks x)))"],
      decls=["pedro"])

# Accessibility (2026-11-25; decided 2026-11-26: the dog is exported, as today).
rcase("A-every-man-a-dog", "Every man has a dog. Peter is a man. It barks.",
      ["(all x iota (imp (p man x) (ind d y iota (and (p dog y) (p has x y)))))",
       "(p man peter)", "(pron it x iota (p barks x))"], decls=["peter"])

# Knowledge against a reading (aida-referents-anaphora-knowledge): a strict
# denial excludes the reading, a presumed one leaves it undecided in AIDA,
# while the tableau takes every sentence as certain.
rcase("K-tom-does-not-bark-strict", "Tom is a cat. Fido is a dog. Tom does not bark (strict). It barks.",
      ["(p cat tom)", "(p dog fido)", "(not (p barks tom))", "(pron it x iota (p barks x))"],
      decls=["tom", "fido"], strict=[2])
rcase("K-tom-does-not-bark-presumed", "Tom is a cat. Fido is a dog. Tom does not bark (presumed). It barks.",
      ["(p cat tom)", "(p dog fido)", "(not (p barks tom))", "(pron it x iota (p barks x))"],
      decls=["tom", "fido"])
rcase("K-nothing-barks-strict", "Tom is a cat. Nothing barks (strict). It barks.",
      ["(p cat tom)", "(all x iota (not (p barks x)))", "(pron it x iota (p barks x))"],
      decls=["tom"], strict=[1])

# Borrowing an identified indefinite (I2, aida-referents-i2-measure).
rcase("I2-farmer", "Pedro is a farmer. A farmer whistles. He sings.",
      ["(p farmer pedro)", "(ind a x iota (p farmer x))", "(pron he x iota (p sings x))"],
      decls=["pedro"])
