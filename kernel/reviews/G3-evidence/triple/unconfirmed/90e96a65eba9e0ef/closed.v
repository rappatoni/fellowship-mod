(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refq_c : iota. 
Parameter refq_d : iota. 
Axiom site_1_1 : ((farmer refq_c) /\ ~((donkey refq_d) -> False)). 
Axiom site_1_2_1_2_1_1_1 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (donkey refq_d)). 
Axiom site_1_2_1_2_1_2 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (farmer refq_c)). 
Axiom site_1_2_1_2_2 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> False)). 
Axiom site_1_2_2 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> False)). 
Theorem typecheck_issue_c_iota_d_iota_farmer_c_donkey_d_closed : ((farmer refq_c) /\ ~((donkey refq_d) -> False)). 
Proof (let b1:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := site_1_1 in (let x_site_1_2_2:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := (let _:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := b1 in (let x_site_1_2_1_2_2:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := (conj (site_1_2_1_2_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
