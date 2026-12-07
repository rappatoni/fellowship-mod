(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter conrad peter : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1 : (((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)). 
Axiom site_1_2_2_1_1_1_1 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((beat peter) conrad)). 
Axiom site_1_2_2_1_1_2 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((beat conrad) peter)). 
Theorem typecheck_brawl_1_closed : (((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)). 
Proof (match classic with or_introl x1 => (let x2:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := x1 in (let b1:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := site_1_1 in (let _:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := (let x2:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := (conj (site_1_2_2_1_1_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
