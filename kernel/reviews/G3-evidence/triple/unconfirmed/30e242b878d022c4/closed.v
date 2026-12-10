(* Coq script *) 
Parameter S : Set. 
Parameter c : S. 
Parameter P Q : (S -> Prop). 
Theorem typecheck_dual_closed : (((forall x:S, (P x)) /\ ~(forall x:S, ((Q x) -> (P x)))) -> False). 
Proof (fun (z_refuted:((forall x:S, (P x)) /\ ~(forall x:S, ((Q x) -> (P x))))) => (match z_refuted with (conj x1 h) => (let a:(forall x:S, (P x)) := x1 in (fun (x:S) => (fun (q:(Q x)) => (a x)))) end)). 
