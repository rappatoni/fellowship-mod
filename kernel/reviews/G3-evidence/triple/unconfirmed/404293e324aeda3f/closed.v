(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter N M : Set. 
Parameter c y : N. 
Parameter m : M. 
Parameter f : (N -> N). 
Parameter P Q : (N -> Prop). 
Parameter R : (N -> (N -> Prop)). 
Axiom q1 : (forall x:N, ((P x) -> (P x))). 
Axiom q2 : (forall x:N, ((P x) -> (P x))). 
Axiom q3 : (forall x z:N, (((R x) z) -> ((R x) z))). 
Axiom q4 : (forall x z:N, (((R x) z) -> ((R x) z))). 
Axiom q5 : ((forall x:N, (P x)) -> (exists z:N, (P z))). 
Axiom q6 : ((forall x:N, ((R x) x)) -> (exists x z:N, ((R x) z))). 
Axiom q7 : ((exists x:N, (P x)) -> (exists z:N, (P z))). 
Axiom q8 : ((exists x z:N, ((R x) z)) -> (exists u:N, (exists v:N, ((R u) v)))). 
Axiom q9 : ((forall x:N, (exists y:N, ((R x) y))) -> (exists z:N, ((R y) z))). 
Axiom q10 : ((forall z:N, ((R y) z)) -> (exists x:N, (forall y:N, ((R x) y)))). 
Axiom q12 : (exists x:N, ((P x) -> (P x))). 
Parameter A : Prop. 
Axiom ax : A. 
Theorem q13_closed : (forall z:N, A). 
Proof (fun (ax:N) => ax). 
