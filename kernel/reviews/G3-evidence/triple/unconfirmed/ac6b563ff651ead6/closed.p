% ac6b563ff651ead6-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(p_C_type, type, p_C: $o).
tff(ax_den_elur1, axiom, ((($true & ~ (p_A)) & ~ (p_B)) => $false)).
tff(ax_den_rule2, axiom, ((p_B & ~ (p_C)) => $false)).
tff(ax_rule1, axiom, (p_B => p_A)).
tff(ax_rule3, axiom, (p_A => p_C)).
tff(ax_rule4, axiom, (p_A => (p_C => $false))).
tff(ax_site_1_1, axiom, p_A).
tff(ax_site_1_2_2_1_1_1_1_1_2_1_1_2_2_1_1_2_2, axiom, (p_A => (p_B => (p_B => (p_B => (p_B => (p_C => (p_C => (p_C => $false))))))))).
tff(ax_site_1_2_2_1_1_1_1_1_2_2, axiom, (p_A => (p_B => (p_B => (p_B => $false))))).
tff(ax_site_1_2_2_1_2_2_1_1_2_1_1, axiom, (p_A => (p_A => p_B))).
tff(ax_site_1_2_2_1_2_2_1_1_2_1_2_1_2_1_1_2_2_1_1_2_2, axiom, (p_A => (p_A => (p_B => (p_B => (p_B => (p_B => (p_C => (p_C => (p_C => $false)))))))))).
tff(statement, conjecture, p_A).
