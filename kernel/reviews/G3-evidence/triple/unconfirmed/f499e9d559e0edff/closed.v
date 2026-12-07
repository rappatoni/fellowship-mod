(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((A /\ ~(B -> A)) -> False). 
Proof (fun (z_refuted:(A /\ ~(B -> A))) => (match z_refuted with (conj x1 p) => (let a:A := x1 in (fun (b:B) => a)) end)). 
