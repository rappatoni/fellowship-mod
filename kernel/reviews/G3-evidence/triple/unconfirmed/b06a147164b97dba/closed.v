(* Coq script *) 
Parameter S : Set. 
Parameter c : S. 
Parameter P Q : (S -> Prop). 
Theorem typecheck_dual_closed : (((forall x:S, (P x)) /\ ~(P c)) -> False). 
Proof (fun (z_refuted:((forall x:S, (P x)) /\ ~(P c))) => (match z_refuted with (conj x1 h) => (x1 c) end)). 
