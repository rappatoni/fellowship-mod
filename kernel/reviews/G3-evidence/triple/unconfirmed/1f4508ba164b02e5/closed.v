(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter conrad peter : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1_1 : ((beat peter) conrad). 
Axiom site_1_2 : ((beat conrad) peter). 
Theorem brawl_closed : (((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)). 
Proof (conj site_1_2 (fun x1 => (match (x1 site_1_1_1) with end))). 
