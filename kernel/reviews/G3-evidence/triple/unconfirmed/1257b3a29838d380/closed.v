(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter Dr : (Pub -> Prop). 
Parameter refq_x : Pub. 
Theorem w_closed : (exists y:Pub, ((Dr y) -> (Dr y))). 
Proof (ex_intro _ refq_x (fun (p:(Dr refq_x)) => p)). 
