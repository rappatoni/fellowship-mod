(* Coq script *) 
Parameter A B C D E : Prop. 
Axiom site_1_1 : B. 
Axiom site_1_2_1_1_1 : (B -> (True /\ ~A)). 
Axiom site_1_2_1_1_2_1_1 : (B -> (True -> A)). 
Axiom site_1_2_1_2 : (B -> (D -> False)). 
Axiom site_1_2_2 : (B -> (C -> False)). 
Theorem t_closed : E. 
Proof (let v:B := site_1_1 in (let x_site_1_2_2:C := (let x_site_1_2_1_2:D := (match (site_1_2_1_1_1 v) with (conj x1 H1) => (let H2:True := x1 in ((site_1_2_1_1_2_1_1 v) H2)) end) in (match ((site_1_2_1_2 v) x_site_1_2_1_2) with end)) in (match ((site_1_2_2 v) x_site_1_2_2) with end))). 
