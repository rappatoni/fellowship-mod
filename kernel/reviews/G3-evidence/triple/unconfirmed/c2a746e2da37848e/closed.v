(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((True /\ ~(A -> A)) -> False). 
Proof (fun (z_refuted:(True /\ ~(A -> A))) => (match z_refuted with (conj x1 p) => (let z:True := x1 in (fun (b:A) => b)) end)). 
