% 8fbc73219d3c3823-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_N_type, type, s_N: $tType).
tff(p_R_type, type, p_R: (s_N * s_N) > $o).
tff(f_a_type, type, f_a: s_N).
tff(f_b_type, type, f_b: s_N).
tff(ax_site_1_1_1, axiom, ((! [X1_a2: s_N] : p_R(X1_a2, f_a)) => $false)).
tff(statement, conjecture, ((! [X2_c: s_N] : (! [X3_a: s_N, X4_a2: s_N] : p_R(X3_a, X2_c))) => $false)).
