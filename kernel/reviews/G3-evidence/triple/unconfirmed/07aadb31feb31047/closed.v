(* Coq script *) 
Parameter A B C D E : Prop. 
Axiom site_1_1 : B. 
Axiom site_1_2_1 : (B -> C). 
Axiom site_1_2_2_1 : (B -> (C -> (True /\ ~A))). 
Axiom site_1_2_2_2_1_1 : (B -> (C -> (True -> A))). 
Theorem t_closed : E. 
Proof (let v:B := site_1_1 in (let x:C := (site_1_2_1 v) in (match ((site_1_2_2_1 v) x) with (conj x1 H1) => (let H2:True := x1 in (((site_1_2_2_2_1_1 v) x) H2)) end))). 
