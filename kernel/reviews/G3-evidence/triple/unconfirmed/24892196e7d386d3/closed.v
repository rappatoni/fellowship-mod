(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((A /\ ~True) -> False). 
Proof (fun (z_refuted:(A /\ ~True)) => (match z_refuted with (conj x1 p) => (let a:A := x1 in I) end)). 
