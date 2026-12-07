% ee5807695984fbfd-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(p_C_type, type, p_C: $o).
tff(p_D_type, type, p_D: $o).
tff(p_E_type, type, p_E: $o).
tff(ax_site_1_1, axiom, p_B).
tff(ax_site_1_2_1_1_1, axiom, (p_B => ($true & ~ (p_A)))).
tff(ax_site_1_2_1_1_2_1_1, axiom, (p_B => ($true => p_A))).
tff(ax_site_1_2_1_2, axiom, (p_B => (p_D => $false))).
tff(ax_site_1_2_2, axiom, (p_B => (p_C => $false))).
tff(statement, conjecture, p_E).
