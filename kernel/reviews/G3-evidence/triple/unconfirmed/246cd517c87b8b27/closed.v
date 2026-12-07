(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter i : Set. 
Parameter P Q : (i -> Prop). 
Parameter upd : (i -> (Prop -> Prop)). 
Parameter c : i. 
Parameter B : Prop. 
Axiom site_1 : (forall x:i, ((P x) -> (P x))). 
Theorem w_closed : (forall x:i, ((P x) -> (P x))). 
Proof site_1. 
