% 030da9834ada1573-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(ax_b, axiom, (! [X1_z: s_Pub] : ((p_Dr(X1_z) => $false) => (? [X2_x: s_Pub] : (p_Dr(X2_x) => (! [X3_y: s_Pub] : p_Dr(X3_y))))))).
tff(ax_site_1_1_1_1_1, axiom, (! [X4_y: s_Pub] : (p_Dr(f_c) => (! [X5_z: s_Pub] : (((p_Dr(X5_z) => $false) => p_Dr(X5_z)) => p_Dr(X5_z)))))).
tff(ax_site_1_1_1_1_2_1_1_1_1_1, axiom, (! [X6_y: s_Pub] : (p_Dr(f_c) => ((p_Dr(X6_y) => $false) => (! [X7_z: s_Pub] : ((p_Dr(X7_z) => $false) => (? [X8_x: s_Pub] : (p_Dr(X8_x) => (! [X9_y: s_Pub] : p_Dr(X9_y)))))))))).
tff(ax_site_1_1_1_1_2_1_1_1_2, axiom, (! [X10_y: s_Pub] : (p_Dr(f_c) => ((p_Dr(X10_y) => $false) => ((? [X11_x: s_Pub] : (p_Dr(X11_x) => (! [X12_y: s_Pub] : p_Dr(X12_y)))) => $false))))).
tff(statement, conjecture, (? [X13_x: s_Pub] : (p_Dr(X13_x) => (! [X14_y: s_Pub] : p_Dr(X14_y))))).
