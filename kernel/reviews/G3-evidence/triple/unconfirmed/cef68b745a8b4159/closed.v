(* Coq script *) 
Parameter P : Prop. 
Theorem c1_closed : ((P /\ ~P) -> False). 
Proof (fun (z_refuted:(P /\ ~P)) => (match z_refuted with (conj x1 k) => x1 end)). 
