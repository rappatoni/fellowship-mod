% 603a6f5bfdbc0ecf-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(f_x0_type, type, f_x0: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(ax_site_1_1_1_2, axiom, (p_Dr(f_x0) => (p_Dr(f_x0) => $false))).
tff(statement, conjecture, (? [X1_x: s_Pub] : (p_Dr(X1_x) => (! [X2_y: s_Pub] : p_Dr(X2_y))))).
