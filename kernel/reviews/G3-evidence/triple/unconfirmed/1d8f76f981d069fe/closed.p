% 1d8f76f981d069fe-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_iota_type, type, s_iota: $tType).
tff(p_farmer_type, type, p_farmer: s_iota > $o).
tff(p_donkey_type, type, p_donkey: s_iota > $o).
tff(p_has_type, type, p_has: (s_iota * s_iota) > $o).
tff(p_beat_type, type, p_beat: (s_iota * s_iota) > $o).
tff(p_kick_type, type, p_kick: (s_iota * s_iota) > $o).
tff(p_bite_type, type, p_bite: (s_iota * s_iota) > $o).
tff(f_refq_u_type, type, f_refq_u: s_iota).
tff(f_refq_v_type, type, f_refq_v: s_iota).
tff(ax_a_farmer_has_a_donkey, axiom, (? [X1_x: s_iota] : (? [X2_y: s_iota] : ((p_farmer(X1_x) & ~ ((p_donkey(X2_y) => $false))) & ~ ((p_has(X1_x, X2_y) => $false)))))).
tff(ax_den_no_farmer_bites_a_donkey, axiom, ((? [X3_x: s_iota] : (? [X4_y: s_iota] : ((p_farmer(X3_x) & ~ ((p_donkey(X4_y) => $false))) & ~ ((p_bite(X3_x, X4_y) => $false))))) => $false)).
tff(ax_site_1_1, axiom, (? [X5_x: s_iota] : (? [X6_y: s_iota] : (((p_farmer(X5_x) & ~ ((p_donkey(X6_y) => $false))) & ~ ((p_has(X5_x, X6_y) => $false))) & ~ ((p_bite(X5_x, X6_y) => $false)))))).
tff(ax_site_1_2_1_2_1_1_1_1_1_1, axiom, ((? [X7_x: s_iota] : (? [X8_y: s_iota] : (((p_farmer(X7_x) & ~ ((p_donkey(X8_y) => $false))) & ~ ((p_has(X7_x, X8_y) => $false))) & ~ ((p_bite(X7_x, X8_y) => $false))))) => p_bite(f_refq_u, f_refq_v))).
tff(ax_site_1_2_1_2_1_1_1_1_2_1_1, axiom, ((? [X9_x: s_iota] : (? [X10_y: s_iota] : (((p_farmer(X9_x) & ~ ((p_donkey(X10_y) => $false))) & ~ ((p_has(X9_x, X10_y) => $false))) & ~ ((p_bite(X9_x, X10_y) => $false))))) => p_has(f_refq_u, f_refq_v))).
tff(ax_site_1_2_1_2_1_1_1_1_2_2_1_1, axiom, ((? [X11_x: s_iota] : (? [X12_y: s_iota] : (((p_farmer(X11_x) & ~ ((p_donkey(X12_y) => $false))) & ~ ((p_has(X11_x, X12_y) => $false))) & ~ ((p_bite(X11_x, X12_y) => $false))))) => p_donkey(f_refq_v))).
tff(ax_site_1_2_1_2_1_1_1_1_2_2_2, axiom, ((? [X13_x: s_iota] : (? [X14_y: s_iota] : (((p_farmer(X13_x) & ~ ((p_donkey(X14_y) => $false))) & ~ ((p_has(X13_x, X14_y) => $false))) & ~ ((p_bite(X13_x, X14_y) => $false))))) => p_farmer(f_refq_u))).
tff(ax_site_1_2_1_2_2, axiom, ((? [X15_x: s_iota] : (? [X16_y: s_iota] : (((p_farmer(X15_x) & ~ ((p_donkey(X16_y) => $false))) & ~ ((p_has(X15_x, X16_y) => $false))) & ~ ((p_bite(X15_x, X16_y) => $false))))) => ((? [X17_x: s_iota] : (? [X18_y: s_iota] : (((p_farmer(X17_x) & ~ ((p_donkey(X18_y) => $false))) & ~ ((p_has(X17_x, X18_y) => $false))) & ~ ((p_bite(X17_x, X18_y) => $false))))) => $false))).
tff(ax_site_1_2_2, axiom, ((? [X19_x: s_iota] : (? [X20_y: s_iota] : (((p_farmer(X19_x) & ~ ((p_donkey(X20_y) => $false))) & ~ ((p_has(X19_x, X20_y) => $false))) & ~ ((p_bite(X19_x, X20_y) => $false))))) => ((? [X21_x: s_iota] : (? [X22_y: s_iota] : (((p_farmer(X21_x) & ~ ((p_donkey(X22_y) => $false))) & ~ ((p_has(X21_x, X22_y) => $false))) & ~ ((p_bite(X21_x, X22_y) => $false))))) => $false))).
tff(statement, conjecture, (? [X23_x: s_iota] : (? [X24_y: s_iota] : (((p_farmer(X23_x) & ~ ((p_donkey(X24_y) => $false))) & ~ ((p_has(X23_x, X24_y) => $false))) & ~ ((p_bite(X23_x, X24_y) => $false)))))).
