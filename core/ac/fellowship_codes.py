"""Fellowship's refusals as the kernel's codes (kernel/SPEC.org Part D).

Moved here from ``kernel/tools/trace_to_cert.py`` (M5) so that the shadow comparison of the
type check (``core/dc/typecheck.py``) can compare the reasons of two refusals.  AI-written
(Claude Opus 5.5).
"""

import re

#: Fellowship's wording -> SPEC Part D code (first match wins).
CODES = [
    (r"(?i)symbols? named .* already defined", "Name_clash"),
    (r"is neither in your hypothesis nor in your conclusion", "Hyp_ccl_match"),
    (r"This is not trivial", "Not_trivial"),
    (r"Where is the goal", "Goal_exists_false"),
    (r"There is only one goal", "No_switch"),
    (r"You need to specify", "Need_args"),
    (r"You don't need to specify any argument", "No_args"),
    (r"Nothing to do in minimal logic", "Minimal_undef"),
    (r"Cowardly refusing", "Elim_coward"),
    (r"Nothing to elim", "No_elim"),
    (r"Tut tut tut", "Instr_misuse"),
    (r"Only the first instructions can be used", "Too_late_logic_switch"),
    (r"Quid erat demonstrandum", "What_qed"),
    (r"This proof is about the discourse referent", "Referent_qed"),
    (r"^Symbol .* undefined", "Undefined"),
    (r"is not a function", "Not_a_fun"),
    (r"is not a predicate", "Not_a_pred"),
    (r"is not a boolean", "Prop_kind"),
    (r"is a proposition, not a sort", "Prop_not_sort"),
    (r"^Function .* cannot be applied", "Fun_apply_err"),
    (r"^Predicate .* cannot be applied", "Pred_apply_err"),
    (r"does not match the type", "Type_mismatch"),
    (r"The sort of the referent .* cannot be inferred", "Referent_sort"),
    (r"The referent .* is used with the sort", "Referent_conflict"),
    (r"is missing from the theorem's referent environment", "Referent_unlisted"),
    (r"a referent stands for an individual or a function|The referent \S+ has the sort", "Referent_kind"),
    (r"Parse error", "Parse_error"),
    (r"affine binder '_' leaked", "Affine_in_context_bug"),
    (r"the process ended", "Process_ended"),
]


def code_of(message: str) -> str:
    for pattern, code in CODES:
        if re.search(pattern, message):
            return code
    return "Unknown"
