% 49dc0083431b4473-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(ax_dne, axiom, (((p_A => $false) => $false) => p_A)).
tff(statement, conjecture, ((($true & ~ (p_A)) => $false) => p_A)).
