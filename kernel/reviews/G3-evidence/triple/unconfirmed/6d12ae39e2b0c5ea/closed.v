(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter N M : Set. 
Parameter c : N. 
Parameter m : M. 
Parameter f : (N -> N). 
Parameter P : (N -> Prop). 
Parameter A : Prop. 
Parameter z : c. 
Axiom site_1 : ((P c) -> False). 
Theorem u_closed : ((P c) -> False). 
Proof (fun (z_refuted:(P c)) => (let x_site_1:(P c) := z_refuted in (match (site_1 x_site_1) with end))). 
