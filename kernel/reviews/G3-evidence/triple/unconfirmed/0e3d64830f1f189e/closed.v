(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B : Prop. 
Axiom site_1_1_2_2 : (((True /\ ~A) -> False) -> (False -> False)). 
Theorem nc_closed : (((True /\ ~A) -> False) -> A). 
Proof (fun (h:((True /\ ~A) -> False)) => (let x_site_1_1_2_2:False := (h (conj I (fun x1 => x1))) in (match ((site_1_1_2_2 h) x_site_1_1_2_2) with end))). 
