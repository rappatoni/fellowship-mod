% 02edf578b75c0764-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_iota_type, type, s_iota: $tType).
tff(f_conrad_type, type, f_conrad: s_iota).
tff(f_peter_type, type, f_peter: s_iota).
tff(f_pedro_type, type, f_pedro: s_iota).
tff(p_beat_type, type, p_beat: (s_iota * s_iota) > $o).
tff(ax_site_1_1, axiom, (p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false)))).
tff(ax_site_1_2_1_2_1_1_1, axiom, ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => p_beat(f_conrad, f_conrad))).
tff(ax_site_1_2_1_2_1_2, axiom, ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => p_beat(f_peter, f_conrad))).
tff(ax_site_1_2_1_2_2, axiom, ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => $false))).
tff(ax_site_1_2_2, axiom, ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => ((p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false))) => $false))).
tff(statement, conjecture, (p_beat(f_peter, f_conrad) & ~ ((p_beat(f_conrad, f_conrad) => $false)))).
