% c65c632c995151a8-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Ind_type, type, s_Ind: $tType).
tff(f_pedro_type, type, f_pedro: s_Ind).
tff(p_farmer_type, type, p_farmer: s_Ind > $o).
tff(p_donkey_type, type, p_donkey: s_Ind > $o).
tff(f_refq_u_type, type, f_refq_u: s_Ind).
tff(ax_site_1_1_1, axiom, (p_farmer(f_refq_u) => (? [X1_y: s_Ind] : p_donkey(X1_y)))).
tff(statement, conjecture, (? [X2_x: s_Ind] : (p_farmer(X2_x) => (? [X3_y: s_Ind] : p_donkey(X3_y))))).
