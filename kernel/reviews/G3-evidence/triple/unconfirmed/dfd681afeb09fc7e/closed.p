% dfd681afeb09fc7e-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(p_C_type, type, p_C: $o).
tff(p_D_type, type, p_D: $o).
tff(ax_a, axiom, p_A).
tff(ax_na, axiom, (p_A => $false)).
tff(ax_site_1_1_1, axiom, p_D).
tff(ax_site_1_2_1_1, axiom, p_C).
tff(ax_site_1_2_2_1_1, axiom, p_B).
tff(ax_site_1_2_2_2, axiom, p_A).
tff(statement, conjecture, (((p_A & ~ ((p_B => $false))) & ~ ((p_C => $false))) & ~ ((p_D => $false)))).
