(* Coq script *) 
Parameter iota : Set. 
Parameter conrad peter : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1 : (((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)). 
Axiom site_1_2_1_2_1_1_1_1 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((beat peter) conrad)). 
Axiom site_1_2_1_2_1_1_2 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((beat conrad) peter)). 
Axiom site_1_2_1_2_2 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> False)). 
Axiom site_1_2_2 : ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> ((((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) -> False)). 
Theorem typecheck_brawl_1_closed : (((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)). 
Proof (let b1:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := site_1_1 in (let x_site_1_2_2:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := (let _:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := b1 in (let x_site_1_2_1_2_2:(((beat conrad) peter) /\ ~(((beat peter) conrad) -> False)) := (conj (site_1_2_1_2_1_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
