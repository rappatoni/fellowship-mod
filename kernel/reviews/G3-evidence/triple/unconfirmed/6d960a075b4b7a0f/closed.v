(* Coq script *) 
Parameter iota : Set. 
Parameter conrad peter pedro : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)). 
Axiom site_1_2_1_2_1_1_1_1 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat peter) pedro)). 
Axiom site_1_2_1_2_1_1_2_1_1 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat conrad) conrad)). 
Axiom site_1_2_1_2_1_1_2_2 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> ((beat peter) conrad)). 
Axiom site_1_2_1_2_2 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> False)). 
Axiom site_1_2_2 : (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> (((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) -> False)). 
Theorem typecheck_fights_1_closed : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)). 
Proof (let b1:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := site_1_1 in (let x_site_1_2_2:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := (let _:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := b1 in (let x_site_1_2_1_2_2:((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) /\ ~(((beat peter) pedro) -> False)) := (conj (conj (site_1_2_1_2_1_1_2_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_2_1_1 b1)) with end))) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
