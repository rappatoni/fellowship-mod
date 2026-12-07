(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C D : Prop. 
Axiom a : A. 
Axiom na : (A -> False). 
Axiom site_1_1_1 : D. 
Axiom site_1_2_1_1 : C. 
Axiom site_1_2_2_1_1 : B. 
Axiom site_1_2_2_2 : A. 
Theorem d_closed : (((A /\ ~(B -> False)) /\ ~(C -> False)) /\ ~(D -> False)). 
Proof (conj (conj (conj site_1_2_2_2 (fun x1 => (match (x1 site_1_2_2_1_1) with end))) (fun x1 => (match (x1 site_1_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1) with end))). 
