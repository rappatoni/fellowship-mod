% be817d60a7633054-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(f_refq_y_type, type, f_refq_y: s_Pub).
tff(ax_b, axiom, (! [X1_z: s_Pub] : ((p_Dr(X1_z) => $false) => (? [X2_x: s_Pub] : (p_Dr(X2_x) => (! [X3_y: s_Pub] : p_Dr(X3_y))))))).
tff(ax_site_1_1_2_1_2_2_1_1_1_1_1_1_1, axiom, (! [X4_y: s_Pub] : ((? [X5_x: s_Pub] : (p_Dr(X5_x) => (! [X6_y: s_Pub] : p_Dr(X6_y)))) => ((? [X7_x: s_Pub] : (p_Dr(X7_x) => (! [X8_y: s_Pub] : p_Dr(X8_y)))) => (p_Dr(f_c) => (! [X9_z: s_Pub] : (((p_Dr(X9_z) => $false) => p_Dr(X9_z)) => p_Dr(X9_z)))))))).
tff(ax_site_1_1_2_1_2_2_1_1_1_1_1_1_2_2_1_1_1_1_2_1_1, axiom, (! [X10_y: s_Pub] : (! [X11_z: s_Pub] : ((? [X12_x: s_Pub] : (p_Dr(X12_x) => (! [X13_y: s_Pub] : p_Dr(X13_y)))) => ((? [X14_x: s_Pub] : (p_Dr(X14_x) => (! [X15_y: s_Pub] : p_Dr(X15_y)))) => (p_Dr(f_c) => ((! [X16_z: s_Pub] : (((p_Dr(X16_z) => $false) => p_Dr(X16_z)) => p_Dr(X16_z))) => (((p_Dr(X11_z) => $false) => p_Dr(X11_z)) => (p_Dr(X11_z) => $false))))))))).
tff(ax_site_1_1_2_1_2_2_1_1_1_1_1_2_1_1_1_1_1_1, axiom, (! [X17_y: s_Pub] : ((? [X18_x: s_Pub] : (p_Dr(X18_x) => (! [X19_y: s_Pub] : p_Dr(X19_y)))) => ((? [X20_x: s_Pub] : (p_Dr(X20_x) => (! [X21_y: s_Pub] : p_Dr(X21_y)))) => (p_Dr(f_c) => ((p_Dr(X17_y) => $false) => (! [X22_z: s_Pub] : ((p_Dr(X22_z) => $false) => (? [X23_x: s_Pub] : (p_Dr(X23_x) => (! [X24_y: s_Pub] : p_Dr(X24_y)))))))))))).
tff(ax_site_1_2, axiom, ((? [X25_x: s_Pub] : (p_Dr(X25_x) => (! [X26_y: s_Pub] : p_Dr(X26_y)))) => ((? [X27_x: s_Pub] : (p_Dr(X27_x) => (! [X28_y: s_Pub] : p_Dr(X28_y)))) => $false))).
tff(statement, conjecture, ((? [X29_x: s_Pub] : (p_Dr(X29_x) => (! [X30_y: s_Pub] : p_Dr(X30_y)))) => $false)).
