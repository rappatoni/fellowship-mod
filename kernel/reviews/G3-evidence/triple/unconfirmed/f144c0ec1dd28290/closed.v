(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_original_closed : ((True /\ ~A) -> (A -> False)). 
Proof (fun (p:(True /\ ~A)) => (fun (x:A) => (match p with (conj x1 b) => (let w:True := x1 in x) end))). 
