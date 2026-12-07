(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_x : iota. 
Parameter refq_y : iota. 
Axiom den_no_farmer_bites_a_donkey : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) -> False). 
Axiom site_1_1_1_1_2_1_1 : (((bite refq_x) refq_y) -> (donkey refq_y)). 
Axiom site_1_1_1_1_2_2 : (((bite refq_x) refq_y) -> (farmer refq_x)). 
Theorem he_does_not_bite_him_closed : (((bite refq_x) refq_y) -> False). 
Proof (fun (z_refuted:((bite refq_x) refq_y)) => (let sth:((bite refq_x) refq_y) := z_refuted in (let y_denial:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) := (ex_intro _ refq_x (ex_intro _ refq_y (conj (conj (site_1_1_1_1_2_2 sth) (fun x1 => (match (x1 (site_1_1_1_1_2_1_1 sth)) with end))) (fun x1 => (match (x1 sth) with end))))) in (match (den_no_farmer_bites_a_donkey y_denial) with end)))). 
