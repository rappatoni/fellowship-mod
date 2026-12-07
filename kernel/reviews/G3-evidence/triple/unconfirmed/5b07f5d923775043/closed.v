(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_original_closed : ((A /\ ~A) -> False). 
Proof (fun (p:(A /\ ~A)) => (match p with (conj x1 b) => (let y:A := x1 in y) end)). 
