% 90e96a65eba9e0ef-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_iota_type, type, s_iota: $tType).
tff(p_farmer_type, type, p_farmer: s_iota > $o).
tff(p_donkey_type, type, p_donkey: s_iota > $o).
tff(p_has_type, type, p_has: (s_iota * s_iota) > $o).
tff(p_bites_type, type, p_bites: (s_iota * s_iota) > $o).
tff(f_refq_c_type, type, f_refq_c: s_iota).
tff(f_refq_d_type, type, f_refq_d: s_iota).
tff(ax_site_1_1, axiom, (p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false)))).
tff(ax_site_1_2_1_2_1_1_1, axiom, ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => p_donkey(f_refq_d))).
tff(ax_site_1_2_1_2_1_2, axiom, ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => p_farmer(f_refq_c))).
tff(ax_site_1_2_1_2_2, axiom, ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => $false))).
tff(ax_site_1_2_2, axiom, ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => ((p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false))) => $false))).
tff(statement, conjecture, (p_farmer(f_refq_c) & ~ ((p_donkey(f_refq_d) => $false)))).
