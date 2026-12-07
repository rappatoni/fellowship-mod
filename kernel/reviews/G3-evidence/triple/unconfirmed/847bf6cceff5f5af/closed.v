(* Coq script *) 
Parameter A B : Prop. 
Axiom site_1_1_1 : (A -> (A -> B)). 
Theorem contra_closed : ((A /\ ~B) -> False). 
Proof (fun (z_refuted:(A /\ ~B)) => (match z_refuted with (conj x1 h) => (let rule:A := x1 in ((site_1_1_1 rule) rule)) end)). 
