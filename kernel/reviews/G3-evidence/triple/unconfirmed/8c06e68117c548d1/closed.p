% 8c06e68117c548d1-closed (aida-kernel tptp; kernel/PLAN.md §7)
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
tff(ax_site_1_1, axiom, ((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false)))).
tff(ax_site_1_2_1_2_1_1_1, axiom, (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => p_has(f_refq_u, f_refq_v))).
tff(ax_site_1_2_1_2_1_2_1_1, axiom, (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => p_donkey(f_refq_v))).
tff(ax_site_1_2_1_2_1_2_2, axiom, (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => p_farmer(f_refq_u))).
tff(ax_site_1_2_1_2_2, axiom, (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => $false))).
tff(ax_site_1_2_2, axiom, (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => (((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false))) => $false))).
tff(statement, conjecture, ((p_farmer(f_refq_u) & ~ ((p_donkey(f_refq_v) => $false))) & ~ ((p_has(f_refq_u, f_refq_v) => $false)))).
