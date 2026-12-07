(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_u : iota. 
Parameter refq_v : iota. 
Axiom den_no_farmer_bites_a_donkey : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) -> False). 
Axiom site_1_1 : (((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)). 
Axiom site_1_2_2_1_1_1 : ((((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) -> ((has refq_u) refq_v)). 
Axiom site_1_2_2_1_2_1_1 : ((((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) -> (donkey refq_v)). 
Axiom site_1_2_2_1_2_2 : ((((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) -> (farmer refq_u)). 
Theorem typecheck_issue_u_iota_v_iota_farmer_u_donkey_v_has_u_v_closed : (((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)). 
Proof (match classic with or_introl x1 => (let x2:(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := x1 in (let b1:(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := site_1_1 in (let _:(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := (let x2:(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:(((farmer refq_u) /\ ~((donkey refq_v) -> False)) /\ ~(((has refq_u) refq_v) -> False)) := (conj (conj (site_1_2_2_1_2_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_2_1_1 b1)) with end))) (fun x2 => (match (x2 (site_1_2_2_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
