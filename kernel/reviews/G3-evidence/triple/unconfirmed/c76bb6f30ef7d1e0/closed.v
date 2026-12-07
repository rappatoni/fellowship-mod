(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_dual_closed : ((True /\ ~(B -> B)) -> False). 
Proof (fun (z_refuted:(True /\ ~(B -> B))) => (match z_refuted with (conj x1 p) => (let a:True := x1 in (fun (b:B) => b)) end)). 
