(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter conrad peter pedro : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1_1 : ((beat peter) pedro). 
Axiom site_1_2_1_1 : ((beat conrad) conrad). 
Axiom site_1_2_2 : ((beat peter) conrad). 
Theorem fights_closed : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)). 
Proof (conj (conj site_1_2_2 (fun x1 => (match (x1 site_1_2_1_1) with end))) (fun x1 => (match (x1 site_1_1_1) with end))). 
