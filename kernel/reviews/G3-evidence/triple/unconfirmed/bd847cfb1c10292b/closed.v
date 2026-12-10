(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_x : iota. 
Parameter refq_y : iota. 
Axiom den_no_farmer_bites_a_donkey : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) -> False). 
Axiom site_1_1 : ((farmer refq_x) /\ ~((donkey refq_y) -> False)). 
Axiom site_1_2_1_2_1_1_1 : (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> (donkey refq_y)). 
Axiom site_1_2_1_2_1_2 : (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> (farmer refq_x)). 
Axiom site_1_2_1_2_2 : (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> False)). 
Axiom site_1_2_2 : (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> (((farmer refq_x) /\ ~((donkey refq_y) -> False)) -> False)). 
Theorem typecheck_issue_x_iota_y_iota_farmer_x_donkey_y_false_closed : ((farmer refq_x) /\ ~((donkey refq_y) -> False)). 
Proof (let b1:((farmer refq_x) /\ ~((donkey refq_y) -> False)) := site_1_1 in (let x_site_1_2_2:((farmer refq_x) /\ ~((donkey refq_y) -> False)) := (let _:((farmer refq_x) /\ ~((donkey refq_y) -> False)) := b1 in (let x_site_1_2_1_2_2:((farmer refq_x) /\ ~((donkey refq_y) -> False)) := (conj (site_1_2_1_2_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
