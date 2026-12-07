% 71ab0d3dff9c3bfb-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(f_x0_type, type, f_x0: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(f_refq_y_type, type, f_refq_y: s_Pub).
tff(ax_site_1_1_2_1_2_2_1_2_2_1_1_1_1_2, axiom, ((? [X1_x: s_Pub] : (p_Dr(X1_x) => (! [X2_y: s_Pub] : p_Dr(X2_y)))) => ((? [X3_x: s_Pub] : (p_Dr(X3_x) => (! [X4_y: s_Pub] : p_Dr(X4_y)))) => ((? [X5_x: s_Pub] : (p_Dr(X5_x) => (! [X6_y: s_Pub] : p_Dr(X6_y)))) => (p_Dr(f_x0) => (p_Dr(f_x0) => $false)))))).
tff(ax_site_1_2, axiom, ((? [X7_x: s_Pub] : (p_Dr(X7_x) => (! [X8_y: s_Pub] : p_Dr(X8_y)))) => ((? [X9_x: s_Pub] : (p_Dr(X9_x) => (! [X10_y: s_Pub] : p_Dr(X10_y)))) => $false))).
tff(statement, conjecture, ((? [X11_x: s_Pub] : (p_Dr(X11_x) => (! [X12_y: s_Pub] : p_Dr(X12_y)))) => $false)).
