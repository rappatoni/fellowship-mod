(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B : Prop. 
Axiom dne : (((A -> False) -> False) -> A). 
Theorem nc_closed : (((True /\ ~A) -> False) -> A). 
Proof (fun (h:((True /\ ~A) -> False)) => (match (h (conj I (fun x1 => x1))) with end)). 
