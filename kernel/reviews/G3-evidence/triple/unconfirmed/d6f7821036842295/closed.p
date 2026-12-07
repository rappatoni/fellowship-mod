% d6f7821036842295-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(p_A_type, type, p_A: $o).
tff(p_B_type, type, p_B: $o).
tff(p_C_type, type, p_C: $o).
tff(p_P_type, type, p_P: $o).
tff(p_Q_type, type, p_Q: $o).
tff(statement, conjecture, ((((p_B => p_A) & ~ (p_A)) & ~ (($true & ~ (p_B)))) => $false)).
