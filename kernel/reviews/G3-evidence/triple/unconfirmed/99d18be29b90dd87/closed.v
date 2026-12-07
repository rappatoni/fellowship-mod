(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C : Prop. 
Axiom rule1 : (B -> A). 
Axiom rule3 : (A -> C). 
Axiom rule4 : (A -> (C -> False)). 
Axiom den_elur1 : (((True /\ ~A) /\ ~B) -> False). 
Axiom den_rule2 : ((B /\ ~C) -> False). 
Axiom site_1_1 : A. 
Axiom site_1_2_2_1_1_1_2_1 : (A -> B). 
Axiom site_1_2_2_1_2_2_1_1_1_1 : (A -> (A -> (B -> False))). 
Theorem typecheck_tester_1_closed : A. 
Proof (match classic with or_introl x1 => (let x2:A := x1 in x2) | or_intror x1 => (let alt1:~A := x1 in (let b1:A := site_1_1 in (let _:A := (let x2:A := b1 in (match (alt1 x2) with end)) in (let x2:A := (match classic with or_introl x2 => (let x3:A := x2 in x3) | or_intror x2 => (let alt2:~A := x2 in (let b2:A := (rule1 (site_1_2_2_1_1_1_2_1 b1)) in (let _:A := (let x3:A := b2 in (match (alt2 x3) with end)) in (let x3:A := (let y_denial:((True /\ ~A) /\ ~B) := (conj (conj I (fun x3 => x3)) (fun x3 => (let x_site_1_2_2_1_2_2_1_1_1_1:B := x3 in (match (((site_1_2_2_1_2_2_1_1_1_1 b1) b2) x_site_1_2_2_1_2_2_1_1_1_1) with end)))) in (match (den_elur1 y_denial) with end)) in (match (alt2 x3) with end))))) end) in (match (alt1 x2) with end))))) end). 
