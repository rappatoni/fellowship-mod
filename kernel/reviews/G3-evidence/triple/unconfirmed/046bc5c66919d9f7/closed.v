(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B : Prop. 
Parameter _ : Prop. 
Axiom site_1 : (A -> A). 
Theorem t_closed : (A -> A). 
Proof site_1. 
