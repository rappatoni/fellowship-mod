(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refq_c : iota. 
Parameter refq_d : iota. 
Axiom site_1_1_1_1_1 : ((bites refq_c) refq_d). 
Axiom site_1_1_1_2_1_1 : (donkey refq_d). 
Axiom site_1_1_1_2_2 : (farmer refq_c). 
Theorem he_bites_it_closed : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bites x) y) -> False)))). 
Proof (ex_intro _ refq_c (ex_intro _ refq_d (conj (conj site_1_1_1_2_2 (fun x1 => (match (x1 site_1_1_1_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1_1_1) with end))))). 
