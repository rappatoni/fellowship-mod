(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refb_a : iota. 
Parameter refb_b : iota. 
Axiom site_1_1 : ((farmer refb_a) /\ ~((donkey refb_b) -> False)). 
Axiom site_1_2_1_2_1_1_1 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (donkey refb_b)). 
Axiom site_1_2_1_2_1_2 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (farmer refb_a)). 
Axiom site_1_2_1_2_2 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> False)). 
Axiom site_1_2_2 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> False)). 
Theorem typecheck_issue_a_iota_b_iota_farmer_a_donkey_b_closed : ((farmer refb_a) /\ ~((donkey refb_b) -> False)). 
Proof (let b1:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := site_1_1 in (let x_site_1_2_2:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := (let _:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := b1 in (let x_site_1_2_1_2_2:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := (conj (site_1_2_1_2_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
