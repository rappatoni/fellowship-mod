% 542b75c7b7327405-closed (aida-kernel tptp; kernel/PLAN.md §7)
tff(s_person_type, type, s_person: $tType).
tff(f_conrad_type, type, f_conrad: s_person).
tff(f_father_type, type, f_father: s_person > s_person).
tff(p_rich_type, type, p_rich: s_person > $o).
tff(p_happy_type, type, p_happy: s_person > $o).
tff(ax_site_1_1, axiom, (p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false)))).
tff(ax_site_1_2_1_2_1_1_1_1, axiom, ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => p_happy(f_father(f_conrad)))).
tff(ax_site_1_2_1_2_1_1_2, axiom, ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => p_rich(f_father(f_conrad)))).
tff(ax_site_1_2_1_2_2, axiom, ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => $false))).
tff(ax_site_1_2_2, axiom, ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => ((p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false))) => $false))).
tff(statement, conjecture, (p_rich(f_father(f_conrad)) & ~ ((p_happy(f_father(f_conrad)) => $false)))).
