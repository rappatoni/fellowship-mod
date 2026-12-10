(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter person : Set. 
Parameter conrad : person. 
Parameter father : (person -> person). 
Parameter rich happy : (person -> Prop). 
Axiom site_1_1 : ((rich (father conrad)) /\ ~((happy (father conrad)) -> False)). 
Axiom site_1_2_2_1_1_1_1 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (happy (father conrad))). 
Axiom site_1_2_2_1_1_2 : (((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) -> (rich (father conrad))). 
Theorem typecheck_h_1_closed : ((rich (father conrad)) /\ ~((happy (father conrad)) -> False)). 
Proof (match classic with or_introl x1 => (let x2:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := x1 in (let b1:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := site_1_1 in (let _:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := (let x2:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:((rich (father conrad)) /\ ~((happy (father conrad)) -> False)) := (conj (site_1_2_2_1_1_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
