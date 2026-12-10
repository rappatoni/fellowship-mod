(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refb_a : iota. 
Parameter refb_b : iota. 
Axiom site_1_1 : ((farmer refb_a) /\ ~((donkey refb_b) -> False)). 
Axiom site_1_2_2_1_1_1 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (donkey refb_b)). 
Axiom site_1_2_2_1_2 : (((farmer refb_a) /\ ~((donkey refb_b) -> False)) -> (farmer refb_a)). 
Theorem typecheck_issue_a_iota_b_iota_farmer_a_donkey_b_closed : ((farmer refb_a) /\ ~((donkey refb_b) -> False)). 
Proof (match classic with or_introl x1 => (let x2:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~((farmer refb_a) /\ ~((donkey refb_b) -> False)) := x1 in (let b1:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := site_1_1 in (let _:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := (let x2:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:((farmer refb_a) /\ ~((donkey refb_b) -> False)) := (conj (site_1_2_2_1_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
