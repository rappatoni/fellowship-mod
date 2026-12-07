% e4f643f361b7ef04-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_Pub_type, type, s_Pub: $tType).
tff(f_c_type, type, f_c: s_Pub).
tff(p_Dr_type, type, p_Dr: s_Pub > $o).
tff(f_refq_x_type, type, f_refq_x: s_Pub).
tff(statement, conjecture, (? [X1_y: s_Pub] : (p_Dr(X1_y) => p_Dr(X1_y)))).
