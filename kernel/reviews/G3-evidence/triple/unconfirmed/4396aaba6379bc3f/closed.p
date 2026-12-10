% 4396aaba6379bc3f-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_B_type, type, p_B: $o).
tff(ax_site_1_1_1, axiom, (p_B & ~ (p_B))).
tff(ax_site_1_1_2_1_2_1_1_1, axiom, ((p_B & ~ (p_B)) => (p_B => $false))).
tff(ax_site_1_1_2_1_2_1_1_2, axiom, ((p_B & ~ (p_B)) => p_B)).
tff(ax_site_1_1_2_1_2_2_1_2_2_2, axiom, ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => $false))))).
tff(ax_site_1_1_2_1_2_2_2, axiom, ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => $false)))).
tff(ax_site_1_1_2_2, axiom, ((p_B & ~ (p_B)) => ((p_B & ~ (p_B)) => $false))).
tff(ax_site_1_2, axiom, ((p_B & ~ (p_B)) => $false)).
tff(statement, conjecture, (p_B & ~ (p_B))).
