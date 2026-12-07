(* Coq script *) 
Parameter person : Set. 
Parameter conrad : person. 
Parameter father : (person -> person). 
Parameter rich happy : (person -> Prop). 
Axiom site_1_1 : ((rich (father conrad)) /\ ~((happy (father conrad)) -> False)). 
Axiom site_1_2_1_2_1_1_1_1 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (happy (father conrad))). 
Axiom site_1_2_1_2_1_1_2 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (rich (father conrad))). 
Axiom site_1_2_1_2_2 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> False)). 
Axiom site_1_2_2 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> False)). 
Theorem typecheck_h_1_closed : ((rich (father conrad)) /\ ~((happy (father conrad)) -> False)). 
Proof (let b1:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := site_1_1 in (let x_site_1_2_2:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := (let _:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := b1 in (let x_site_1_2_1_2_2:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := (conj (site_1_2_1_2_1_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
