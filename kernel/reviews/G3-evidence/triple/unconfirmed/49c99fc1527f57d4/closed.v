(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Axiom site_1_1_2 : (False -> False). 
Theorem typecheck_dual_closed : (((A -> False) /\ ~(True /\ ~A)) -> False). 
Proof (fun (z_refuted:((A -> False) /\ ~(True /\ ~A))) => (match z_refuted with (conj x1 n) => (let x_site_1_1_2:False := (x1 (let x1:(True /\ ~A) := (conj I (fun x2 => x2)) in (match (n x1) with end))) in (match (site_1_1_2 x_site_1_1_2) with end)) end)). 
