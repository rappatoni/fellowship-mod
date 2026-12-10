% 654d0358eefaf397-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_iota_type, type, s_iota: $tType).
tff(p_farmer_type, type, p_farmer: s_iota > $o).
tff(p_donkey_type, type, p_donkey: s_iota > $o).
tff(p_has_type, type, p_has: (s_iota * s_iota) > $o).
tff(p_bites_type, type, p_bites: (s_iota * s_iota) > $o).
tff(f_refq_c_type, type, f_refq_c: s_iota).
tff(f_refq_d_type, type, f_refq_d: s_iota).
tff(ax_site_1_1_1_1_1, axiom, p_bites(f_refq_c, f_refq_d)).
tff(ax_site_1_1_1_2_1_1, axiom, p_donkey(f_refq_d)).
tff(ax_site_1_1_1_2_2, axiom, p_farmer(f_refq_c)).
tff(statement, conjecture, (? [X1_x: s_iota] : (? [X2_y: s_iota] : ((p_farmer(X1_x) & ~ ((p_donkey(X2_y) => $false))) & ~ ((p_bites(X1_x, X2_y) => $false)))))).
