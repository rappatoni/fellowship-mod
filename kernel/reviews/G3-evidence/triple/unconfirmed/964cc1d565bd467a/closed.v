(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refb_a : iota. 
Parameter refb_b : iota. 
Axiom site_1_1_1_1_1 : ((has refb_a) refb_b). 
Axiom site_1_1_1_2_1_1 : (donkey refb_b). 
Axiom site_1_1_1_2_2 : (farmer refb_a). 
Theorem a_farmer_has_a_donkey_closed : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Proof (ex_intro _ refb_a (ex_intro _ refb_b (conj (conj site_1_1_1_2_2 (fun x1 => (match (x1 site_1_1_1_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1_1_1) with end))))). 
