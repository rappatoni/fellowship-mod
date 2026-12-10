(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Ind : Set. 
Parameter pedro : Ind. 
Parameter farmer : (Ind -> Prop). 
Parameter donkey : (Ind -> Prop). 
Parameter refq_u : Ind. 
Axiom site_1_1_1 : ((farmer refq_u) -> (exists y:Ind, (donkey y))). 
Theorem rally_closed : (exists x:Ind, ((farmer x) -> (exists y:Ind, (donkey y)))). 
Proof (ex_intro _ refq_u (fun (h:(farmer refq_u)) => (site_1_1_1 h))). 
