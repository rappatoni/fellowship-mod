% 39797ebded20d495-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Ind_type, type, s_Ind: $tType).
tff(f_pedro_type, type, f_pedro: s_Ind).
tff(p_farmer_type, type, p_farmer: s_Ind > $o).
tff(p_donkey_type, type, p_donkey: s_Ind > $o).
tff(f_refq_u_type, type, f_refq_u: s_Ind).
tff(f_refq_w_type, type, f_refq_w: s_Ind).
tff(ax_site_1_1, axiom, (? [X1_x: s_Ind] : (p_farmer(X1_x) => (? [X2_y: s_Ind] : p_donkey(X2_y))))).
tff(ax_site_1_2_2_1_1_1_1_1_1, axiom, ((? [X3_x: s_Ind] : (p_farmer(X3_x) => (? [X4_y: s_Ind] : p_donkey(X4_y)))) => (p_farmer(f_refq_u) => (? [X5_y: s_Ind] : p_donkey(X5_y))))).
tff(ax_site_1_2_2_1_1_1_1_1_2_2_1_1_1_1, axiom, ((? [X6_x: s_Ind] : (p_farmer(X6_x) => (? [X7_y: s_Ind] : p_donkey(X7_y)))) => (p_farmer(f_refq_u) => ((? [X8_y: s_Ind] : p_donkey(X8_y)) => p_donkey(f_refq_w))))).
tff(ax_site_1_2_2_1_1_1_1_1_2_2_1_1_2_2_1_1_1, axiom, ((? [X9_x: s_Ind] : (p_farmer(X9_x) => (? [X10_y: s_Ind] : p_donkey(X10_y)))) => (p_farmer(f_refq_u) => ((? [X11_y: s_Ind] : p_donkey(X11_y)) => ((? [X12_y: s_Ind] : p_donkey(X12_y)) => p_donkey(f_pedro)))))).
tff(ax_site_1_2_2_1_1_1_1_1_2_2_1_1_2_2_1_1_2_2_1, axiom, ((? [X13_x: s_Ind] : (p_farmer(X13_x) => (? [X14_y: s_Ind] : p_donkey(X14_y)))) => (p_farmer(f_refq_u) => ((? [X15_y: s_Ind] : p_donkey(X15_y)) => ((? [X16_y: s_Ind] : p_donkey(X16_y)) => (p_donkey(f_pedro) => p_donkey(f_pedro))))))).
tff(ax_site_1_2_2_1_1_2_2_1_1_1_1, axiom, ((? [X17_x: s_Ind] : (p_farmer(X17_x) => (? [X18_y: s_Ind] : p_donkey(X18_y)))) => ((? [X19_x: s_Ind] : (p_farmer(X19_x) => (? [X20_y: s_Ind] : p_donkey(X20_y)))) => (p_farmer(f_pedro) => (? [X21_y: s_Ind] : p_donkey(X21_y)))))).
tff(ax_site_1_2_2_1_1_2_2_1_1_1_2_2_1_1_1_1, axiom, ((? [X22_x: s_Ind] : (p_farmer(X22_x) => (? [X23_y: s_Ind] : p_donkey(X23_y)))) => ((? [X24_x: s_Ind] : (p_farmer(X24_x) => (? [X25_y: s_Ind] : p_donkey(X25_y)))) => (p_farmer(f_pedro) => ((? [X26_y: s_Ind] : p_donkey(X26_y)) => p_donkey(f_refq_w)))))).
tff(ax_site_1_2_2_1_1_2_2_1_1_1_2_2_1_1_2_2_1_1_1, axiom, ((? [X27_x: s_Ind] : (p_farmer(X27_x) => (? [X28_y: s_Ind] : p_donkey(X28_y)))) => ((? [X29_x: s_Ind] : (p_farmer(X29_x) => (? [X30_y: s_Ind] : p_donkey(X30_y)))) => (p_farmer(f_pedro) => ((? [X31_y: s_Ind] : p_donkey(X31_y)) => ((? [X32_y: s_Ind] : p_donkey(X32_y)) => p_donkey(f_pedro))))))).
tff(ax_site_1_2_2_1_1_2_2_1_1_1_2_2_1_1_2_2_1_1_2_2_1, axiom, ((? [X33_x: s_Ind] : (p_farmer(X33_x) => (? [X34_y: s_Ind] : p_donkey(X34_y)))) => ((? [X35_x: s_Ind] : (p_farmer(X35_x) => (? [X36_y: s_Ind] : p_donkey(X36_y)))) => (p_farmer(f_pedro) => ((? [X37_y: s_Ind] : p_donkey(X37_y)) => ((? [X38_y: s_Ind] : p_donkey(X38_y)) => (p_donkey(f_pedro) => p_donkey(f_pedro)))))))).
tff(statement, conjecture, (? [X39_x: s_Ind] : (p_farmer(X39_x) => (? [X40_y: s_Ind] : p_donkey(X40_y))))).
