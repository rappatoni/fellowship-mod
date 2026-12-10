(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter i : Set. 
Parameter P Q : (i -> Prop). 
Parameter upd : (i -> (Prop -> Prop)). 
Parameter c : i. 
Parameter B : Prop. 
Axiom site_1 : ((upd c) B). 
Theorem u_closed : ((upd c) B). 
Proof site_1. 
