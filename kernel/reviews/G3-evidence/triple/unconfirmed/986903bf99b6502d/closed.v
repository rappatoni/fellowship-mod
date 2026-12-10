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
Axiom site_1_1_2_1 : ((forall x:N, (P x)) -> ((P (f c)) -> False)). 
Theorem t_closed : ((forall x:N, (P x)) -> (exists y:N, (P y))). 
Proof (fun (h:(forall x:N, (P x))) => (let x_site_1_1_2_1:(P (f c)) := (h (f c)) in (match ((site_1_1_2_1 h) x_site_1_1_2_1) with end))). 
