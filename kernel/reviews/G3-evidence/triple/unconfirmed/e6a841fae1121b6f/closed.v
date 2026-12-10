(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has bites : (iota -> (iota -> Prop)). 
Parameter refb_a : iota. 
Parameter refb_b : iota. 
Axiom site_1_1 : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Axiom site_1_2_1_2_1_1_1_1_1_1 : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> ((has refb_a) refb_b)). 
Axiom site_1_2_1_2_1_1_1_1_2_1_1 : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> (donkey refb_b)). 
Axiom site_1_2_1_2_1_1_1_1_2_2 : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> (farmer refb_a)). 
Axiom site_1_2_1_2_2 : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> False)). 
Axiom site_1_2_2 : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) -> False)). 
Theorem typecheck_issue_exists_x_iota_exists_y_iota_farmer_x_donkey_y_has_x_y_closed : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Proof (let b1:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) := site_1_1 in (let x_site_1_2_2:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) := (let _:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) := b1 in (let x_site_1_2_1_2_2:(exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))) := (ex_intro _ refb_a (ex_intro _ refb_b (conj (conj (site_1_2_1_2_1_1_1_1_2_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1_2_1_1 b1)) with end))) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1_1_1 b1)) with end))))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
