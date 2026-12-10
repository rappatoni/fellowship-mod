% 2e0a4f1748683a76-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(f_x0_type, type, f_x0: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(ax_site_1_1_1_1_1, axiom, (! [X1_y: s_Pub] : (p_Dr(f_c) => (? [X2_x: s_Pub] : (p_Dr(X2_x) => (! [X3_y: s_Pub] : p_Dr(X3_y))))))).
tff(ax_site_1_1_1_1_2, axiom, (! [X4_y: s_Pub] : (p_Dr(f_c) => ((? [X5_x: s_Pub] : (p_Dr(X5_x) => (! [X6_y: s_Pub] : p_Dr(X6_y)))) => $false)))).
tff(statement, conjecture, (? [X7_x: s_Pub] : (p_Dr(X7_x) => (! [X8_y: s_Pub] : p_Dr(X8_y))))).
