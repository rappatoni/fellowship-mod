(* Coq script *) 
Parameter A B C P Q : Prop. 
Theorem typecheck_original_closed : ((B /\ ~B) -> False). 
Proof (fun (p:(B /\ ~B)) => (match p with (conj x1 b) => (let y:B := x1 in y) end)). 
