(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter person : Set. 
Parameter conrad : person. 
Parameter father : (person -> person). 
Parameter rich happy : (person -> Prop). 
Axiom site_1_1_1 : (happy (father conrad)). 
Axiom site_1_2 : (rich (father conrad)). 
Theorem h_closed : ((rich (father conrad)) /\ ~((happy (father conrad)) -> False)). 
Proof (conj site_1_2 (fun x1 => (match (x1 site_1_1_1) with end))). 
