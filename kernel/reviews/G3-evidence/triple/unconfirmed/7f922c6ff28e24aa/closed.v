(* Coq script *) 
Parameter A B : Prop. 
Theorem c1_closed : ((A /\ ~A) -> False). 
Proof (fun (z_refuted:(A /\ ~A)) => (match z_refuted with (conj x1 h) => x1 end)). 
