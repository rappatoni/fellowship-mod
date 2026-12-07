(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter Pub : Set. 
Parameter c : Pub. 
Parameter x0 : Pub. 
Parameter Dr : (Pub -> Prop). 
Axiom site_1_1 : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Axiom site_1_2_2_1_2_2_1_1_1_1_2 : ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) -> ((Dr x0) -> ((Dr x0) -> False)))). 
Theorem typecheck_b_closed : (exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))). 
Proof (match classic with or_introl x1 => (let x2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x1 in x2) | or_intror x1 => (let alt1:~(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x1 in (let b1:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := site_1_1 in (let _:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let x2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b1 in (match (alt1 x2) with end)) in (let x2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (match classic with or_introl x2 => (let x3:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x2 in x3) | or_intror x2 => (let alt2:~(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x2 in (let b2:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (match classic with or_introl x3 => (let x4:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x3 in x4) | or_intror x3 => (let a:~(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := x3 in (let x4:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (ex_intro _ c (fun (h:(Dr c)) => (fun (y:Pub) => (let x4:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b1 in (match (a x4) with end))))) in (match (a x4) with end))) end) in (let _:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (let x3:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := b2 in (match (alt2 x3) with end)) in (let x3:(exists x:Pub, ((Dr x) -> (forall y:Pub, (Dr y)))) := (ex_intro _ x0 (fun (d:(Dr x0)) => (let x_site_1_2_2_1_2_2_1_1_1_1_2:(Dr x0) := d in (match ((((site_1_2_2_1_2_2_1_1_1_1_2 b1) b2) d) x_site_1_2_2_1_2_2_1_1_1_1_2) with end)))) in (match (alt2 x3) with end))))) end) in (match (alt1 x2) with end))))) end). 
