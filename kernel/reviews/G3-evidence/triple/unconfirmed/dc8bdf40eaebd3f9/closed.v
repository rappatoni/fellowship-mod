(* Coq script *) 
Parameter A B C D E : Prop. 
Axiom site_1_1_1 : (True /\ ~A). 
Axiom site_1_1_2_1_1 : (True -> A). 
Axiom site_1_2 : (B -> False). 
Theorem t_closed : E. 
Proof (let x_site_1_2:B := (match site_1_1_1 with (conj x1 H1) => (let H2:True := x1 in (site_1_1_2_1_1 H2)) end) in (match (site_1_2 x_site_1_2) with end)). 
