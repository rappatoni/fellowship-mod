(* Coq script *) 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter x0 : Pub. 
Parameter Dr : (Pub -> Prop). 
Axiom site_1_1 : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Axiom site_1_2_1_2_1_1_1_1_1_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((Dr x0) -> ((Dr x0) -> False))). 
Axiom site_1_2_1_2_1_2_1_2_1_1_1_1_1_2 : (forall y:Pub, ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((Dr c) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False))))). 
Axiom site_1_2_1_2_1_2_1_2_1_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False))). 
Axiom site_1_2_1_2_1_2_1_2_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False))). 
Axiom site_1_2_1_2_1_2_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False))). 
Axiom site_1_2_1_2_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False)). 
Axiom site_1_2_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> False)). 
Theorem typecheck_a_closed : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Proof (let b1:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := site_1_1 in (let x_site_1_2_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let _:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b1 in (let x_site_1_2_1_2_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let b2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (ex_intro _ x0 (fun (d:(Dr x0)) => (let x_site_1_2_1_2_1_1_1_1_1_2:(Dr x0) := d in (match (((site_1_2_1_2_1_1_1_1_1_2 b1) d) x_site_1_2_1_2_1_1_1_1_1_2) with end)))) in (let x_site_1_2_1_2_1_2_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let _:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b2 in (let x_site_1_2_1_2_1_2_1_2_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let x_site_1_2_1_2_1_2_1_2_1_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (ex_intro _ c (fun (h:(Dr c)) => (fun (y:Pub) => (let x_site_1_2_1_2_1_2_1_2_1_1_1_1_1_2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b2 in (match (((((site_1_2_1_2_1_2_1_2_1_1_1_1_1_2 y) b1) b2) h) x_site_1_2_1_2_1_2_1_2_1_1_1_1_1_2) with end))))) in (match (((site_1_2_1_2_1_2_1_2_1_2 b1) b2) x_site_1_2_1_2_1_2_1_2_1_2) with end)) in (match (((site_1_2_1_2_1_2_1_2_2 b1) b2) x_site_1_2_1_2_1_2_1_2_2) with end))) in (match (((site_1_2_1_2_1_2_2 b1) b2) x_site_1_2_1_2_1_2_2) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
