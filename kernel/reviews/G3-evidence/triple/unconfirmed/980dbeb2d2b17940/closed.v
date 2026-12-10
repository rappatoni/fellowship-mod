(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((P /\ ~(P /\ ~(Q /\ ~P))) -> False). 
Proof (fun (z_refuted:(P /\ ~(P /\ ~(Q /\ ~P)))) => (match z_refuted with (conj x1 f) => (let a:P := x1 in (conj a (fun x2 => (match x2 with (conj x3 x) => (let b:Q := x3 in a) end)))) end)). 
