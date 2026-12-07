(* Coq script *) 
Parameter iota : Set. 
Parameter conrad peter pedro : iota. 
Parameter beat : (iota -> (iota -> Prop)). 
Axiom site_1_1 : (((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)). 
Axiom site_1_2_1_2_1_1_1 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> ((beat conrad) conrad)). 
Axiom site_1_2_1_2_1_2 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> ((beat peter) conrad)). 
Axiom site_1_2_1_2_2 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> False)). 
Axiom site_1_2_2 : ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> ((((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) -> False)). 
Theorem typecheck_issue_beat_peter_conrad_beat_conrad_conrad_1_closed : (((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)). 
Proof (let b1:(((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) := site_1_1 in (let x_site_1_2_2:(((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) := (let _:(((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) := b1 in (let x_site_1_2_1_2_2:(((beat peter) conrad) /\ ~(((beat conrad) conrad) -> False)) := (conj (site_1_2_1_2_1_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1 b1)) with end))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
