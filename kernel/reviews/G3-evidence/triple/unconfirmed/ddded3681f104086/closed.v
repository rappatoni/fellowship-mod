(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter A B C P Q : Prop. 
Theorem typecheck_original_closed : (A -> (A /\ ~False)). 
Proof (fun (x:A) => (conj x (fun x1 => (match x1 with end)))). 
