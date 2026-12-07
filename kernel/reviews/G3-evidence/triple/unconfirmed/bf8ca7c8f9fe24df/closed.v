(* Coq script *) 
Require Import Classical. 
Arguments classic {P}. 
Parameter form : Set. 
Parameter termf : Set. 
Parameter botf : form. 
Parameter andf orf implf : (form -> (form -> form)). 
Parameter forallf existsf : ((termf -> form) -> form). 
Parameter truef : (form -> Prop). 
Axiom andfi : (forall p:form, (forall q:form, ((truef p) -> ((truef q) -> (truef ((andf p) q)))))). 
Axiom andfe1 : (forall p:form, (forall q:form, ((truef ((andf p) q)) -> (truef p)))). 
Axiom andfe2 : (forall p:form, (forall q:form, ((truef ((andf p) q)) -> (truef q)))). 
Axiom orfi1 : (forall p:form, (forall q:form, ((truef p) -> (truef ((orf p) q))))). 
Axiom orfi2 : (forall p:form, (forall q:form, ((truef q) -> (truef ((orf p) q))))). 
Axiom orfe : (forall p:form, (forall q:form, (forall r:form, ((truef ((orf p) q)) -> (((truef p) -> (truef r)) -> (((truef q) -> (truef r)) -> (truef r))))))). 
Axiom implfi : (forall p:form, (forall q:form, (((truef p) -> (truef q)) -> (truef ((implf p) q))))). 
Axiom implfe : (forall p:form, (forall q:form, ((truef ((implf p) q)) -> ((truef p) -> (truef q))))). 
Axiom botfe : (forall p:form, ((truef botf) -> (truef p))). 
Axiom forallfi : (forall f:(termf -> form), ((forall x:termf, (truef (f x))) -> (truef (forallf f)))). 
Axiom forallfe : (forall f:(termf -> form), (forall x:termf, ((truef (forallf f)) -> (truef (f x))))). 
Axiom existsfi : (forall f:(termf -> form), (forall x:termf, ((truef (f x)) -> (truef (existsf f))))). 
Axiom existsfe : (forall f:(termf -> form), (forall c:form, ((truef (existsf f)) -> ((forall x:termf, ((truef (f x)) -> (truef c))) -> (truef c))))). 
Parameter P : (termf -> form). 
Parameter c : termf. 
Axiom all_ex : ((truef (forallf P)) -> (truef (existsf P))). 
Axiom all_all : ((truef (forallf P)) -> (truef (forallf P))). 
Theorem ex_elim_closed : ((truef (existsf P)) -> ((forall x:termf, ((truef (P x)) -> (truef botf))) -> (truef botf))). 
Proof (fun (H:(truef (existsf P))) => (fun (K:(forall x:termf, ((truef (P x)) -> (truef botf)))) => ((((existsfe P) botf) H) K))). 
