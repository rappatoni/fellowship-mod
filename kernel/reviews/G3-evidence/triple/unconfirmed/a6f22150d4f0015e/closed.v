(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter iota : Set. 
Parameter conrad peter pedro : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)). 
Axiom site_1_2_2_1_1_1_1 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat peter) pedro)). 
Axiom site_1_2_2_1_1_2_1_1 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat conrad) conrad)). 
Axiom site_1_2_2_1_1_2_2 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat peter) conrad)). 
Theorem typecheck_fights_1_closed : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)). 
Proof (match classic with or_introl x1 => (let x2:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := x1 in x2) | or_intror x1 => (let alt1:~((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := x1 in (let b1:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := site_1_1 in (let _:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := (let x2:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := b1 in (match (alt1 x2) with end)) in (let x2:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := (conj (conj (site_1_2_2_1_1_2_2 b1) (fun x2 => (match (x2 (site_1_2_2_1_1_2_1_1 b1)) with end))) (fun x2 => (match (x2 (site_1_2_2_1_1_1_1 b1)) with end))) in (match (alt1 x2) with end))))) end). 
