(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((A /\ ~A) -> False). 
Proof (fun (z_refuted:(A /\ ~A)) => (match z_refuted with (conj x1 x) => (let a:A := x1 in a) end)). 
