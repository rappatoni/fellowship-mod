(* Coq script *) 
Parameter A B C D : Prop. 
Axiom a : A. 
Axiom na : (A -> False). 
Theorem r_closed : ((True /\ ~A) -> False). 
Proof (fun (z_refuted:(True /\ ~A)) => (match z_refuted with (conj x1 x) => (let H1:True := x1 in a) end)). 
