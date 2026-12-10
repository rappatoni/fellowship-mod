% 295309eb1137e9e8-closed (aida-kernel tptp; kernel/PLAN.md §7)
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
tff(ax_q10, axiom, ((! [X2_z: s_N] : p_R(f_y, X2_z)) => (? [X3_x: s_N] : (! [X4_y: s_N] : p_R(X3_x, X4_y))))).
tff(ax_q2, axiom, (! [X5_x: s_N] : (p_P(X5_x) => p_P(X5_x)))).
tff(ax_q3, axiom, (! [X6_x: s_N, X7_z: s_N] : (p_R(X6_x, X7_z) => p_R(X6_x, X7_z)))).
tff(ax_q4, axiom, (! [X8_x: s_N, X9_z: s_N] : (p_R(X8_x, X9_z) => p_R(X8_x, X9_z)))).
tff(ax_q5, axiom, ((! [X10_x: s_N] : p_P(X10_x)) => (? [X11_z: s_N] : p_P(X11_z)))).
tff(ax_q6, axiom, ((! [X12_x: s_N] : p_R(X12_x, X12_x)) => (? [X13_x: s_N, X14_z: s_N] : p_R(X13_x, X14_z)))).
tff(ax_q7, axiom, ((? [X15_x: s_N] : p_P(X15_x)) => (? [X16_z: s_N] : p_P(X16_z)))).
tff(ax_q8, axiom, ((? [X17_x: s_N, X18_z: s_N] : p_R(X17_x, X18_z)) => (? [X19_u: s_N] : (? [X20_v: s_N] : p_R(X19_u, X20_v))))).
tff(ax_q9, axiom, ((! [X21_x: s_N] : (? [X22_y: s_N] : p_R(X21_x, X22_y))) => (? [X23_z: s_N] : p_R(f_y, X23_z)))).
tff(statement, conjecture, (? [X24_x: s_N] : (p_P(X24_x) => p_P(X24_x)))).
