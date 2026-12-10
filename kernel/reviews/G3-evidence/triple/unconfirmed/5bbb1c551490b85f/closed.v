(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((P /\ ~(P /\ ~(Q /\ ~P))) -> False). 
Proof (fun (z_refuted:(P /\ ~(P /\ ~(Q /\ ~P)))) => (match z_refuted with (conj x1 f) => (let a:P := x1 in (let x1:(P /\ ~(Q /\ ~P)) := (conj a (fun x2 => (match x2 with (conj x3 x) => (let b:Q := x3 in (let x1:P := a in (match (x x1) with end))) end))) in (match (f x1) with end))) end)). 
