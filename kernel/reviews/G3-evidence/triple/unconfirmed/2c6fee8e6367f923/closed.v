(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((A /\ ~(True /\ ~(True /\ ~A))) -> False). 
Proof (fun (z_refuted:(A /\ ~(True /\ ~(True /\ ~A)))) => (match z_refuted with (conj x1 f) => (let a:A := x1 in (let x1:(True /\ ~(True /\ ~A)) := (conj I (fun x2 => (match x2 with (conj x3 x) => (let z:True := x3 in (let x1:A := a in (match (x x1) with end))) end))) in (match (f x1) with end))) end)). 
