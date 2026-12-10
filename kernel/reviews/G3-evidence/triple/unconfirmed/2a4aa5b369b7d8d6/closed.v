(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((A /\ ~(True /\ ~(True /\ ~A))) -> False). 
Proof (fun (z_refuted:(A /\ ~(True /\ ~(True /\ ~A)))) => (match z_refuted with (conj x1 f) => (let a:A := x1 in (conj I (fun x2 => (match x2 with (conj x3 x) => (let z:True := x3 in a) end)))) end)). 
