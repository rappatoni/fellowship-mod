(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_x : iota. 
Parameter refq_y : iota. 
Axiom den_no_farmer_bites_a_donkey : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) -> False). 
Axiom site_1_1_1_2_2_1_1_2_2_1_1_1_2_1_1 : (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (donkey refq_y))))). 
Axiom site_1_1_1_2_2_1_1_2_2_1_1_1_2_2 : (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (farmer refq_x))))). 
Axiom site_1_1_1_2_2_2 : (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> False))). 
Axiom site_1_1_2 : (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> False)). 
Axiom site_1_2 : (((bite refq_x) refq_y) -> (((bite refq_x) refq_y) -> False)). 
Theorem typecheck_issue_x_iota_y_iota_bite_x_y_closed : (((bite refq_x) refq_y) -> False). 
Proof (fun (z_refuted:((bite refq_x) refq_y)) => (let alt2:((bite refq_x) refq_y) := z_refuted in (let x_site_1_2:((bite refq_x) refq_y) := (let x_site_1_1_2:((bite refq_x) refq_y) := (let _:((bite refq_x) refq_y) := alt2 in (let alt1:((bite refq_x) refq_y) := alt2 in (let x_site_1_1_1_2_2_2:((bite refq_x) refq_y) := (let _:((bite refq_x) refq_y) := (let he_does_not_bite_him:((bite refq_x) refq_y) := alt1 in (let sth:((bite refq_x) refq_y) := he_does_not_bite_him in (let y_denial:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) := (ex_intro _ refq_x (ex_intro _ refq_y (conj (conj ((((site_1_1_1_2_2_1_1_2_2_1_1_1_2_2 alt2) alt1) he_does_not_bite_him) sth) (fun x1 => (match (x1 ((((site_1_1_1_2_2_1_1_2_2_1_1_1_2_1_1 alt2) alt1) he_does_not_bite_him) sth)) with end))) (fun x1 => (match (x1 sth) with end))))) in (match (den_no_farmer_bites_a_donkey y_denial) with end)))) in alt1) in (match (((site_1_1_1_2_2_2 alt2) alt1) x_site_1_1_1_2_2_2) with end)))) in (match ((site_1_1_2 alt2) x_site_1_1_2) with end)) in (match ((site_1_2 alt2) x_site_1_2) with end)))). 
