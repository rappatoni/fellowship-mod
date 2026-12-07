(* Coq script *) 
Parameter P : Prop. 
Theorem lnc_closed : ((P /\ ~P) -> False). 
Proof (fun (H2:(P /\ ~P)) => (match H2 with (conj x1 h) => (let k:P := x1 in k) end)). 
