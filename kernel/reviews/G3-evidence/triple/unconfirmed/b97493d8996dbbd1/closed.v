(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C : Prop. 
Axiom rule1 : (B -> A). 
Axiom rule3 : (A -> C). 
Axiom rule4 : (A -> (C -> False)). 
Axiom den_elur1 : (((True /\ ~A) /\ ~B) -> False). 
Axiom den_rule2 : ((B /\ ~C) -> False). 
Axiom site_1_1_1 : (B -> False). 
Theorem tester2_closed : A. 
Proof (let y_denial:((True /\ ~A) /\ ~B) := (conj (conj I (fun x1 => x1)) (fun x1 => (let x_site_1_1_1:B := x1 in (match (site_1_1_1 x_site_1_1_1) with end)))) in (match (den_elur1 y_denial) with end)). 
