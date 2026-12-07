(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_u : iota. 
Parameter refq_v : iota. 
Axiom site_1_1_1_1_1 : ((bite refq_u) refq_v). 
Axiom site_1_1_1_2_1_1 : ((has refq_u) refq_v). 
Axiom site_1_1_1_2_2_1_1 : (donkey refq_v). 
Axiom site_1_1_1_2_2_2 : (farmer refq_u). 
Theorem interpretation1_closed : (exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))). 
Proof (ex_intro _ refq_u (ex_intro _ refq_v (conj (conj (conj site_1_1_1_2_2_2 (fun x1 => (match (x1 site_1_1_1_2_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1_1_1) with end))))). 
