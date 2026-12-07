(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter x0 : Pub. 
Parameter Dr : (Pub -> Prop). 
Axiom site_1_1_1_2 : ((Dr x0) -> ((Dr x0) -> False)). 
Theorem b_closed : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Proof (ex_intro _ x0 (fun (d:(Dr x0)) => (let x_site_1_1_1_2:(Dr x0) := d in (match ((site_1_1_1_2 d) x_site_1_1_1_2) with end)))). 
