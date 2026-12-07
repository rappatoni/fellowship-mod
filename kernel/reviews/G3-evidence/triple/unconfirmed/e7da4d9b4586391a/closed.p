% e7da4d9b4586391a-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(f_refq_y_type, type, f_refq_y: s_Pub).
tff(ax_b, axiom, (! [X1_z: s_Pub] : ((p_Dr(X1_z) => $false) => (? [X2_x: s_Pub] : (p_Dr(X2_x) => (! [X3_y: s_Pub] : p_Dr(X3_y))))))).
tff(ax_site_1_1_2_1_2_2_1_1_1_1_1_1, axiom, (! [X4_y: s_Pub] : ((? [X5_x: s_Pub] : (p_Dr(X5_x) => (! [X6_y: s_Pub] : p_Dr(X6_y)))) => ((? [X7_x: s_Pub] : (p_Dr(X7_x) => (! [X8_y: s_Pub] : p_Dr(X8_y)))) => (p_Dr(f_c) => (! [X9_z: s_Pub] : (((p_Dr(X9_z) => $false) => p_Dr(X9_z)) => p_Dr(X9_z)))))))).
tff(ax_site_1_1_2_1_2_2_1_1_1_1_1_2_1_1_1_1_1_1, axiom, (! [X10_y: s_Pub] : ((? [X11_x: s_Pub] : (p_Dr(X11_x) => (! [X12_y: s_Pub] : p_Dr(X12_y)))) => ((? [X13_x: s_Pub] : (p_Dr(X13_x) => (! [X14_y: s_Pub] : p_Dr(X14_y)))) => (p_Dr(f_c) => ((p_Dr(X10_y) => $false) => (! [X15_z: s_Pub] : ((p_Dr(X15_z) => $false) => (? [X16_x: s_Pub] : (p_Dr(X16_x) => (! [X17_y: s_Pub] : p_Dr(X17_y)))))))))))).
tff(ax_site_1_2, axiom, ((? [X18_x: s_Pub] : (p_Dr(X18_x) => (! [X19_y: s_Pub] : p_Dr(X19_y)))) => ((? [X20_x: s_Pub] : (p_Dr(X20_x) => (! [X21_y: s_Pub] : p_Dr(X21_y)))) => $false))).
tff(statement, conjecture, ((? [X22_x: s_Pub] : (p_Dr(X22_x) => (! [X23_y: s_Pub] : p_Dr(X23_y)))) => $false)).
