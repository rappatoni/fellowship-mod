(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter Dr : (Pub -> Prop). 
Axiom b : (forall z:Pub, (((Dr z) -> False) -> (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))))). 
Axiom site_1_1_1_1_1 : (forall y:Pub, ((Dr c) -> (forall z:Pub, ((((Dr z) -> False) -> (Dr z)) -> (Dr z))))). 
Axiom site_1_1_1_1_2_1_1_1_1_1 : (forall y:Pub, ((Dr c) -> (((Dr y) -> False) -> (forall z:Pub, (((Dr z) -> False) -> (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y))))))))). 
Axiom site_1_1_1_1_2_1_1_1_2 : (forall y:Pub, ((Dr c) -> (((Dr y) -> False) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False)))). 
Theorem a_closed : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Proof (ex_intro _ c (fun (h:(Dr c)) => (fun (y:Pub) => ((((site_1_1_1_1_1 y) h) y) (fun (n:((Dr y) -> False)) => (let x_site_1_1_1_1_2_1_1_1_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (((((site_1_1_1_1_2_1_1_1_1_1 y) h) n) y) n) in (match ((((site_1_1_1_1_2_1_1_1_2 y) h) n) x_site_1_1_1_1_2_1_1_1_2) with end))))))). 
