(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : (((A -> False) /\ ~(True /\ ~A)) -> False). 
Proof (fun (z_refuted:((A -> False) /\ ~(True /\ ~A))) => (match z_refuted with (conj x1 n) => (match (x1 (let x1:(True /\ ~A) := (conj I (fun x2 => x2)) in (match (n x1) with end))) with end) end)). 
