% 314796492cafa705-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(f_refq_y_type, type, f_refq_y: s_Pub).
tff(ax_b, axiom, (! [X1_z: s_Pub] : ((p_Dr(X1_z) => $false) => (? [X2_x: s_Pub] : (p_Dr(X2_x) => (! [X3_y: s_Pub] : p_Dr(X3_y))))))).
tff(ax_site_1_1_1, axiom, (? [X4_x: s_Pub] : (p_Dr(X4_x) => (! [X5_y: s_Pub] : p_Dr(X5_y))))).
tff(ax_site_1_1_2_2_1_1_1_1_1_1_1, axiom, (! [X6_y: s_Pub] : ((? [X7_x: s_Pub] : (p_Dr(X7_x) => (! [X8_y: s_Pub] : p_Dr(X8_y)))) => (p_Dr(f_c) => (! [X9_z: s_Pub] : (((p_Dr(X9_z) => $false) => p_Dr(X9_z)) => p_Dr(X9_z))))))).
tff(ax_site_1_1_2_2_1_1_1_1_1_1_2_2_1_1_1_1_2_1_1, axiom, (! [X10_y: s_Pub] : (! [X11_z: s_Pub] : ((? [X12_x: s_Pub] : (p_Dr(X12_x) => (! [X13_y: s_Pub] : p_Dr(X13_y)))) => (p_Dr(f_c) => ((! [X14_z: s_Pub] : (((p_Dr(X14_z) => $false) => p_Dr(X14_z)) => p_Dr(X14_z))) => (((p_Dr(X11_z) => $false) => p_Dr(X11_z)) => (p_Dr(X11_z) => $false)))))))).
tff(ax_site_1_1_2_2_1_1_1_1_1_2_1_1_1_1_1_1, axiom, (! [X15_y: s_Pub] : ((? [X16_x: s_Pub] : (p_Dr(X16_x) => (! [X17_y: s_Pub] : p_Dr(X17_y)))) => (p_Dr(f_c) => ((p_Dr(X15_y) => $false) => (! [X18_z: s_Pub] : ((p_Dr(X18_z) => $false) => (? [X19_x: s_Pub] : (p_Dr(X19_x) => (! [X20_y: s_Pub] : p_Dr(X20_y))))))))))).
tff(statement, conjecture, (? [X21_x: s_Pub] : (p_Dr(X21_x) => (! [X22_y: s_Pub] : p_Dr(X22_y))))).
