(* Coq script *) 
Parameter iota : Set. 
Parameter farmer donkey : (iota -> Prop). 
Parameter has beat kick bite : (iota -> (iota -> Prop)). 
Axiom a_farmer_has_a_donkey : (exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)))). 
Parameter refq_u : iota. 
Parameter refq_v : iota. 
Axiom den_no_farmer_bites_a_donkey : ((exists x:iota, (exists y:iota, (((farmer x) /\ ~((donkey y) -> False)) /\ ~(((bite x) y) -> False)))) -> False). 
Axiom site_1_1 : (exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))). 
Axiom site_1_2_1_2_1_1_1_1_1_1 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> ((bite refq_u) refq_v)). 
Axiom site_1_2_1_2_1_1_1_1_2_1_1 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> ((has refq_u) refq_v)). 
Axiom site_1_2_1_2_1_1_1_1_2_2_1_1 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> (donkey refq_v)). 
Axiom site_1_2_1_2_1_1_1_1_2_2_2 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> (farmer refq_u)). 
Axiom site_1_2_1_2_2 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> False)). 
Axiom site_1_2_2 : ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> ((exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) -> False)). 
Theorem typecheck_issue_exists_x_iota_exists_y_iota_farmer_x_donkey_y_has_x_y_bite_x_y_closed : (exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))). 
Proof (let b1:(exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) := site_1_1 in (let x_site_1_2_2:(exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) := (let _:(exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) := b1 in (let x_site_1_2_1_2_2:(exists x:iota, (exists y:iota, ((((farmer x) /\ ~((donkey y) -> False)) /\ ~(((has x) y) -> False)) /\ ~(((bite x) y) -> False)))) := (ex_intro _ refq_u (ex_intro _ refq_v (conj (conj (conj (site_1_2_1_2_1_1_1_1_2_2_2 b1) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1_2_2_1_1 b1)) with end))) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1_2_1_1 b1)) with end))) (fun x1 => (match (x1 (site_1_2_1_2_1_1_1_1_1_1 b1)) with end))))) in (match ((site_1_2_1_2_2 b1) x_site_1_2_1_2_2) with end))) in (match ((site_1_2_2 b1) x_site_1_2_2) with end))). 
