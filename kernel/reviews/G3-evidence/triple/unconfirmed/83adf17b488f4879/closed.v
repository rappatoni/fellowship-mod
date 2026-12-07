(* Coq script *) 
Parameter S : Set. 
Parameter c : S. 
Parameter P Q : (S -> Prop). 
Theorem typecheck_dual_closed : (((P c) /\ ~(exists x:S, (P x))) -> False). 
Proof (fun (z_refuted:((P c) /\ ~(exists x:S, (P x)))) => (match z_refuted with (conj x1 h) => (let a:(P c) := x1 in (ex_intro _ c a)) end)). 
