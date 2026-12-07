(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter x0 : Pub. 
Parameter Dr : (Pub -> Prop). 
Axiom site_1_1_1_1_1 : (forall y:Pub, ((Dr c) -> (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))))). 
Axiom site_1_1_1_1_2 : (forall y:Pub, ((Dr c) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False))). 
Theorem a_closed : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Proof (ex_intro _ c (fun (h:(Dr c)) => (fun (y:Pub) => (let x_site_1_1_1_1_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := ((site_1_1_1_1_1 y) h) in (match (((site_1_1_1_1_2 y) h) x_site_1_1_1_1_2) with end))))). 
