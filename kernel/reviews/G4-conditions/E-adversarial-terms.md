| certificate | expected | aida-kernel check | aida_kernel.check_certificate |
|---|---|---|---|
| affine-keeps-theorem | accepted strict | accepted strict | accepted strict |
| affine-variable | refused Affine_first_order_binder | refused Affine_first_order_binder at root | refused Affine_first_order_binder at root |
| annotation-mismatch | refused ? | refused AnnotationMismatch at 1 | refused AnnotationMismatch at 1 |
| anti-full | accepted strict | accepted strict | accepted strict |
| anti-minimal | refused Minimal_undef at 2 | refused Minimal_undef at 2 | refused Minimal_undef at 2 |
| binder-named-as-sort | refused Name_clash | refused Name_clash at root | refused Name_clash at root |
| binder-sort | refused AnnotationMismatch | refused AnnotationMismatch at root | refused AnnotationMismatch at root |
| bool-alias | refused Predicate_variable | refused Predicate_variable at root | refused Predicate_variable at root |
| bound-names-instantiated | accepted strict | accepted strict | accepted strict |
| bound-names-literal | refused Not_trivial | refused Not_trivial at 1 | refused Not_trivial at 1 |
| closing-denial-and-conclusion-lj | accepted strict | accepted strict | accepted strict |
| closing-denial-and-conclusion-lk | refused Not_trivial | refused Not_trivial at 1.1.2 | refused Not_trivial at 1.1.2 |
| closing-names-taken | accepted | accepted | accepted |
| closing-site-under-variables | accepted | accepted | accepted |
| colam-outer-lj | refused Hyp_ccl_match | refused Hyp_ccl_match at 1.2.1 | refused Hyp_ccl_match at 1.2.1 |
| colam-outer-lk | accepted strict | accepted strict | accepted strict |
| colam-own | accepted strict | accepted strict | accepted strict |
| denial-as-term | refused Hyp_ccl_match | refused Hyp_ccl_match at 1 | refused Hyp_ccl_match at 1 |
| drinker-lj | refused Hyp_ccl_match | refused Hyp_ccl_match at 1.1.1.1.1.1.1.1.2 | refused Hyp_ccl_match at 1.1.1.1.1.1.1.1.2 |
| drinker-lk | accepted strict | accepted strict | accepted strict |
| eigen-clash | refused Name_clash | refused Name_clash at 1.1.2 | refused Name_clash at 1.1.2 |
| eigen-escape | refused Not_trivial | refused Not_trivial at 1.1.2.1 | refused Not_trivial at 1.1.2.1 |
| ex-falso-full | accepted strict | accepted strict | accepted strict |
| ex-falso-minimal | refused Minimal_undef | refused Minimal_undef at 2 | refused Minimal_undef at 2 |
| exists-several-names-swapped | refused Not_trivial | refused Not_trivial at 1.1 | refused Not_trivial at 1.1 |
| exists-several-names | accepted strict | accepted strict | accepted strict |
| false-against-true | refused ConstructorMismatch | refused ConstructorMismatch at root | refused ConstructorMismatch at root |
| formula-agrees | accepted strict | accepted strict | accepted strict |
| formula-is-a-sort | refused Prop_kind | refused Prop_kind at 1 | refused Prop_kind at 1 |
| formula-left-out | accepted strict | accepted strict | accepted strict |
| formula-out-of-scope | refused Undefined | refused Undefined at 1 | refused Undefined at 1 |
| formula-undeclared | refused Undefined | refused Undefined at 1 | refused Undefined at 1 |
| formula-wrong-sides-agree | refused Not_trivial | refused Not_trivial at 1.1 | refused Not_trivial at 1.1 |
| function-witness-captured-claim | refused Not_trivial | refused Not_trivial at 1.2.1 | refused Not_trivial at 1.2.1 |
| function-witness-renames | accepted strict | accepted strict | accepted strict |
| hidden-theorem | refused Not_trivial | refused Not_trivial at 1 | refused Not_trivial at 1 |
| hypothesis-named-as-variable | refused Name_clash | refused Name_clash at 1 | refused Name_clash at 1 |
| inner-binder-of-same-name | accepted strict | accepted strict | accepted strict |
| inner-binder-substituted-claim | refused Not_trivial | refused Not_trivial at 2.1.2 | refused Not_trivial at 2.1.2 |
| mutilde-term-outer-lj | refused Hyp_ccl_match | refused Hyp_ccl_match at 1.2.1.2 | refused Hyp_ccl_match at 1.2.1.2 |
| mutilde-term-outer-lk | accepted strict | accepted strict | accepted strict |
| negation-annotation | accepted strict | accepted strict | accepted strict |
| negation-spellings | accepted strict | accepted strict | accepted strict |
| nested-same-name-instances | accepted strict | accepted strict | accepted strict |
| nested-same-name-wrong | refused Not_trivial | refused Not_trivial at 2.1.1 | refused Not_trivial at 2.1.1 |
| pair-against-forall | refused ConstructorMismatch | refused ConstructorMismatch at root | refused ConstructorMismatch at root |
| peirce-lj | refused Hyp_ccl_match | refused Hyp_ccl_match at 1.1.2.1.1.2 | refused Hyp_ccl_match at 1.1.2.1.1.2 |
| peirce-lk | accepted strict | accepted strict | accepted strict |
| predicate-alias | refused Predicate_variable | refused Predicate_variable at root | refused Predicate_variable at root |
| predicate-variable-instance | refused Predicate_variable | refused Predicate_variable at 2 | refused Predicate_variable at 2 |
| rebinding-lj | accepted strict | accepted strict | accepted strict |
| rebinding-lk | refused Name_clash | refused Name_clash at 1.1 | refused Name_clash at 1.1 |
| referent-not-strict | accepted | accepted | accepted |
| rename-first-variant | accepted strict | accepted strict | accepted strict |
| rename-not-another-variant | refused Not_trivial | refused Not_trivial at 1.2.1 | refused Not_trivial at 1.2.1 |
| rename-own-unused-name | refused Not_trivial | refused Not_trivial at 1.2.1 | refused Not_trivial at 1.2.1 |
| rename-variant-in-the-witness-captured | refused Not_trivial | refused Not_trivial at 1.1.2.1 | refused Not_trivial at 1.1.2.1 |
| rename-variant-in-the-witness | accepted strict | accepted strict | accepted strict |
| rename-variant-taken | accepted strict | accepted strict | accepted strict |
| renaming-capture-claim | refused Not_trivial | refused Not_trivial at 1.2.1.1 | refused Not_trivial at 1.2.1.1 |
| renaming-lj | accepted strict | accepted strict | accepted strict |
| renaming-lk | accepted strict | accepted strict | accepted strict |
| renaming-wrong-annotation | refused AnnotationMismatch | refused AnnotationMismatch at 1.2.1.1 | refused AnnotationMismatch at 1.2.1.1 |
| repeated-name | accepted strict | accepted strict | accepted strict |
| scope-ok | accepted strict | accepted strict | accepted strict |
| self-witness | accepted strict | accepted strict | accepted strict |
| several-names-capture-same-variable | refused Name_clash | refused Name_clash at 1 | refused Name_clash at 1 |
| several-names-capture | refused Not_trivial | refused Not_trivial at 1.1.2.1 | refused Not_trivial at 1.1.2.1 |
| several-names-order-swapped | refused Not_trivial | refused Not_trivial at 2.1.1 | refused Not_trivial at 2.1.1 |
| several-names-order | accepted strict | accepted strict | accepted strict |
| sites-lj | accepted | accepted | accepted |
| sites-lk | accepted | accepted | accepted |
| sub-denial-axiom | accepted strict | accepted strict | accepted strict |
| sub-swapped | refused Hyp_ccl_match | refused Hyp_ccl_match at 1 | refused Hyp_ccl_match at 1 |
| theorem-as-context | refused Hyp_ccl_match | refused Hyp_ccl_match at 2 | refused Hyp_ccl_match at 2 |
| true-against-false | refused ConstructorMismatch | refused ConstructorMismatch at root | refused ConstructorMismatch at root |
| two-variables-in-scope | accepted strict | accepted strict | accepted strict |
| two-witnesses-one-variable | refused Name_clash | refused Name_clash at 1.1.2.1.2 | refused Name_clash at 1.1.2.1.2 |
| two-witnesses-two-variables | refused Not_trivial | refused Not_trivial at 1.1.2.1.2.1.2.1 | refused Not_trivial at 1.1.2.1.2.1.2.1 |
| underscore-declared | refused Affine_in_context_bug | refused Affine_in_context_bug at root | refused Affine_in_context_bug at root |
| underscore-theorem | accepted strict | accepted strict | accepted strict |
| variable-in-a-hypothesis-renamed | refused Not_trivial | refused Not_trivial at 1.1.1 | refused Not_trivial at 1.1.1 |
| variable-in-a-hypothesis | refused Name_clash | refused Name_clash at 1.1 | refused Name_clash at 1.1 |
| variable-named-as-conclusion | refused Name_clash | refused Name_clash at 1.1 | refused Name_clash at 1.1 |
| variable-named-as-constant | refused Name_clash | refused Name_clash at root | refused Name_clash at root |
| variable-named-as-hypothesis | refused Name_clash | refused Name_clash at 1 | refused Name_clash at 1 |
| variable-named-as-root-wrapper | accepted strict | accepted strict | accepted strict |
| variable-named-as-theorem | accepted strict | accepted strict | accepted strict |
| variable-reused-in-a-sibling-scope | accepted strict | accepted strict | accepted strict |
| variable-used-after-its-scope | refused Undefined | refused Undefined at 1.2 | refused Undefined at 1.2 |
| witness-applied | accepted | accepted | accepted |
| witness-captured-annotation | refused ? | refused AnnotationMismatch at 1.1.1 | refused AnnotationMismatch at 1.1.1 |
| witness-captured-claim | refused Not_trivial | refused Not_trivial at 1.1.1.2.1 | refused Not_trivial at 1.1.1.2.1 |
| witness-function | refused Type_mismatch | refused Type_mismatch at root | refused Type_mismatch at root |
| witness-not-a-function | refused Not_a_fun | refused Not_a_fun at root | refused Not_a_fun at root |
| witness-other-sort | refused Type_mismatch | refused Type_mismatch at root | refused Type_mismatch at root |
| witness-out-of-scope | refused Undefined | refused Undefined at root | refused Undefined at root |
| witness-renames-inner-binder | accepted strict | accepted strict | accepted strict |
