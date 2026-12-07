(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refq_c : iota. 
Parameter refq_d : iota. 
Axiom site_1_1 : ((farmer refq_c) /\ ~((donkey refq_d) -> False)). 
Axiom site_1_2_2_1_1_1 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (donkey refq_d)). 
Axiom site_1_2_2_1_2 : (((farmer refq_c) /\ ~((donkey refq_d) -> False)) -> (farmer refq_c)). 
Theorem typecheck_issue_c_iota_d_iota_farmer_c_donkey_d_closed : ((farmer refq_c) /\ ~((donkey refq_d) -> False)). 
Proof (match classic with or_introl x1 => (let x2:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~((farmer refq_c) /\ ~((donkey refq_d) -> False)) := x1 in (let b1:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := site_1_1 in (let _:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := (let x2:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:((farmer refq_c) /\ ~((donkey refq_d) -> False)) := (conj (site_1_2_2_1_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
