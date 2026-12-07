% 6122448794357cb6-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_S_type, type, s_S: $tType).
tff(f_c_type, type, f_c: s_S).
tff(p_P_type, type, p_P: s_S > $o).
tff(p_Q_type, type, p_Q: s_S > $o).
tff(statement, conjecture, (((! [X1_x: s_S] : p_P(X1_x)) & ~ (p_P(f_c))) => $false)).
