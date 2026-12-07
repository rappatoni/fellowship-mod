% 60bb6f89b53c4a3e-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(p_C_type, type, p_C: $o).
tff(p_D_type, type, p_D: $o).
tff(ax_a, axiom, p_A).
tff(ax_na, axiom, (p_A => $false)).
tff(statement, conjecture, (($true & ~ (p_A)) => $false)).
