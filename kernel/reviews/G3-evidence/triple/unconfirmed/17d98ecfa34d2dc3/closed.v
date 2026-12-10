(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A : Prop. 
Axiom site_1_1_2 : ((forall x:Prop, x) -> ((forall x:Prop, x) -> False)). 
Theorem t_closed : ((forall x:Prop, x) -> A). 
Proof (fun (h:(forall x:Prop, x)) => (let x_site_1_1_2:(forall x:Prop, x) := h in (match ((site_1_1_2 h) x_site_1_1_2) with end))). 
