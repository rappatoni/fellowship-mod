(* Coq script *) 
Parameter B : Prop. 
Axiom site_1_1_1 : (B /\ ~B). 
Axiom site_1_1_2_1_2_1_1_1 : ((B /\ ~B) -> (B -> False)). 
Axiom site_1_1_2_1_2_1_1_2 : ((B /\ ~B) -> B). 
Axiom site_1_1_2_1_2_2_1_2_2_2 : ((B /\ ~B) -> ((B /\ ~B) -> ((B /\ ~B) -> ((B /\ ~B) -> False)))). 
Axiom site_1_1_2_1_2_2_2 : ((B /\ ~B) -> ((B /\ ~B) -> ((B /\ ~B) -> False))). 
Axiom site_1_1_2_2 : ((B /\ ~B) -> ((B /\ ~B) -> False)). 
Axiom site_1_2 : ((B /\ ~B) -> False). 
Theorem typecheck_attacked_1_closed : (B /\ ~B). 
Proof (let x_site_1_2:(B /\ ~B) := (let b1:(B /\ ~B) := site_1_1_1 in (let x_site_1_1_2_2:(B /\ ~B) := (let _:(B /\ ~B) := b1 in (let b2:(B /\ ~B) := (conj (site_1_1_2_1_2_1_1_2 b1) (fun x1 => (let x_site_1_1_2_1_2_1_1_1:B := x1 in (match ((site_1_1_2_1_2_1_1_1 b1) x_site_1_1_2_1_2_1_1_1) with end)))) in (let x_site_1_1_2_1_2_2_2:(B /\ ~B) := (let alt3:(B /\ ~B) := b2 in (let _:(B /\ ~B) := (let _:(B /\ ~B) := (let tset:(B /\ ~B) := alt3 in (match tset with (conj x1 x) => x1 end)) in alt3) in (let x_site_1_1_2_1_2_2_1_2_2_2:(B /\ ~B) := b2 in (match ((((site_1_1_2_1_2_2_1_2_2_2 b1) b2) alt3) x_site_1_1_2_1_2_2_1_2_2_2) with end)))) in (match (((site_1_1_2_1_2_2_2 b1) b2) x_site_1_1_2_1_2_2_2) with end)))) in (match ((site_1_1_2_2 b1) x_site_1_1_2_2) with end))) in (match (site_1_2 x_site_1_2) with end)). 
