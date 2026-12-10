% 98d2ecd579d91946-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_iota_type, type, s_iota: $tType).
tff(p_farmer_type, type, p_farmer: s_iota > $o).
tff(p_donkey_type, type, p_donkey: s_iota > $o).
tff(p_has_type, type, p_has: (s_iota * s_iota) > $o).
tff(p_bites_type, type, p_bites: (s_iota * s_iota) > $o).
tff(f_refb_a_type, type, f_refb_a: s_iota).
tff(f_refb_b_type, type, f_refb_b: s_iota).
tff(ax_site_1_1, axiom, (p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false)))).
tff(ax_site_1_2_1_2_1_1_1, axiom, ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => p_donkey(f_refb_b))).
tff(ax_site_1_2_1_2_1_2, axiom, ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => p_farmer(f_refb_a))).
tff(ax_site_1_2_1_2_2, axiom, ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => $false))).
tff(ax_site_1_2_2, axiom, ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => ((p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false))) => $false))).
tff(statement, conjecture, (p_farmer(f_refb_a) & ~ ((p_donkey(f_refb_b) => $false)))).
