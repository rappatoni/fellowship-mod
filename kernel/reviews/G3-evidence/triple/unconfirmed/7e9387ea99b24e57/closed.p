% 7e9387ea99b24e57-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_N_type, type, s_N: $tType).
tff(s_M_type, type, s_M: $tType).
tff(f_c_type, type, f_c: s_N).
tff(f_y_type, type, f_y: s_N).
tff(f_m_type, type, f_m: s_M).
tff(f_f_type, type, f_f: s_N > s_N).
tff(p_P_type, type, p_P: s_N > $o).
tff(p_Q_type, type, p_Q: s_N > $o).
tff(p_R_type, type, p_R: (s_N * s_N) > $o).
tff(p_A_type, type, p_A: $o).
tff(ax_ax, axiom, p_A).
tff(ax_q1, axiom, (! [X1_x: s_N] : (p_P(X1_x) => p_P(X1_x)))).
tff(ax_q10, axiom, ((! [X2_z: s_N] : p_R(f_y, X2_z)) => (? [X3_x: s_N] : (! [X4_y: s_N] : p_R(X3_x, X4_y))))).
tff(ax_q12, axiom, (? [X5_x: s_N] : (p_P(X5_x) => p_P(X5_x)))).
tff(ax_q2, axiom, (! [X6_x: s_N] : (p_P(X6_x) => p_P(X6_x)))).
tff(ax_q3, axiom, (! [X7_x: s_N, X8_z: s_N] : (p_R(X7_x, X8_z) => p_R(X7_x, X8_z)))).
tff(ax_q4, axiom, (! [X9_x: s_N, X10_z: s_N] : (p_R(X9_x, X10_z) => p_R(X9_x, X10_z)))).
tff(ax_q5, axiom, ((! [X11_x: s_N] : p_P(X11_x)) => (? [X12_z: s_N] : p_P(X12_z)))).
tff(ax_q6, axiom, ((! [X13_x: s_N] : p_R(X13_x, X13_x)) => (? [X14_x: s_N, X15_z: s_N] : p_R(X14_x, X15_z)))).
tff(ax_q7, axiom, ((? [X16_x: s_N] : p_P(X16_x)) => (? [X17_z: s_N] : p_P(X17_z)))).
tff(ax_q8, axiom, ((? [X18_x: s_N, X19_z: s_N] : p_R(X18_x, X19_z)) => (? [X20_u: s_N] : (? [X21_v: s_N] : p_R(X20_u, X21_v))))).
tff(ax_q9, axiom, ((! [X22_x: s_N] : (? [X23_y: s_N] : p_R(X22_x, X23_y))) => (? [X24_z: s_N] : p_R(f_y, X24_z)))).
tff(statement, conjecture, (! [X25_z: s_N] : p_A)).
