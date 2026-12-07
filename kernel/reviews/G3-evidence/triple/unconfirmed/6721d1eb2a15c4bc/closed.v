(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((((B -> A) /\ ~A) /\ ~(True /\ ~B)) -> False). 
Proof (fun (z_refuted:(((B -> A) /\ ~A) /\ ~(True /\ ~B))) => (match z_refuted with (conj x1 n) => (match x1 with (conj x2 x) => (let x1:A := (x2 (let x1:(True /\ ~B) := (conj I (fun x3 => x3)) in (match (n x1) with end))) in (match (x x1) with end)) end) end)). 
