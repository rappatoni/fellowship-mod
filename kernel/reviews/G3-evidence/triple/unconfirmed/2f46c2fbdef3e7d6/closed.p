% 2f46c2fbdef3e7d6-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_N_type, type, s_N: $tType).
tff(s_M_type, type, s_M: $tType).
tff(f_c_type, type, f_c: s_N).
tff(f_y_type, type, f_y: s_N).
tff(f_m_type, type, f_m: s_M).
tff(f_f_type, type, f_f: s_N > s_N).
tff(p_P_type, type, p_P: s_N > $o).
tff(p_Q_type, type, p_Q: s_N > $o).
tff(p_R_type, type, p_R: (s_N * s_N) > $o).
tff(ax_q1, axiom, (! [X1_x: s_N] : (p_P(X1_x) => p_P(X1_x)))).
tff(ax_q2, axiom, (! [X2_x: s_N] : (p_P(X2_x) => p_P(X2_x)))).
tff(ax_q3, axiom, (! [X3_x: s_N, X4_z: s_N] : (p_R(X3_x, X4_z) => p_R(X3_x, X4_z)))).
tff(ax_q4, axiom, (! [X5_x: s_N, X6_z: s_N] : (p_R(X5_x, X6_z) => p_R(X5_x, X6_z)))).
tff(ax_q5, axiom, ((! [X7_x: s_N] : p_P(X7_x)) => (? [X8_z: s_N] : p_P(X8_z)))).
tff(ax_q6, axiom, ((! [X9_x: s_N] : p_R(X9_x, X9_x)) => (? [X10_x: s_N, X11_z: s_N] : p_R(X10_x, X11_z)))).
tff(ax_q7, axiom, ((? [X12_x: s_N] : p_P(X12_x)) => (? [X13_z: s_N] : p_P(X13_z)))).
tff(ax_q8, axiom, ((? [X14_x: s_N, X15_z: s_N] : p_R(X14_x, X15_z)) => (? [X16_u: s_N] : (? [X17_v: s_N] : p_R(X16_u, X17_v))))).
tff(ax_q9, axiom, ((! [X18_x: s_N] : (? [X19_y: s_N] : p_R(X18_x, X19_y))) => (? [X20_z: s_N] : p_R(f_y, X20_z)))).
tff(statement, conjecture, ((! [X21_z: s_N] : p_R(f_y, X21_z)) => (? [X22_x: s_N] : (! [X23_y: s_N] : p_R(X22_x, X23_y))))).
