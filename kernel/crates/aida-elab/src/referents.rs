//! The sorts of a statement's discourse referents (SPEC A.6).

use aida_kernel::{prop_sort, term_sort, Error, FoTerm, Name, Prop, PropId, Sigma, Sort, SortId, Store, TermId};

pub fn is_referent(st: &Store, n: Name) -> Result<bool, Error> {
    let t = st.text(n)?;
    Ok(t.len() > 1 && (t.starts_with('?') || t.starts_with('!')))
}

fn referents_of_term(st: &Store, t: TermId, acc: &mut Vec<Name>) -> Result<(), Error> {
    match st.term_node(t)? {
        FoTerm::Sym(n) => {
            if is_referent(st, *n)? && !acc.contains(n) {
                acc.push(*n);
            }
        }
        FoTerm::App(f, a) => {
            let (f, a) = (*f, *a);
            referents_of_term(st, f, acc)?;
            referents_of_term(st, a, acc)?;
        }
    }
    Ok(())
}

/// The referents of a proposition, in order of first occurrence.
pub fn referents_of_prop(st: &Store, p: PropId) -> Result<Vec<Name>, Error> {
    fn go(st: &Store, p: PropId, acc: &mut Vec<Name>) -> Result<(), Error> {
        match st.prop_node(p)? {
            Prop::True | Prop::False | Prop::Sym(_) => Ok(()),
            Prop::App(q, t) => {
                let (q, t) = (*q, *t);
                go(st, q, acc)?;
                referents_of_term(st, t, acc)
            }
            Prop::Neg(q) => go(st, *q, acc),
            Prop::Bin(_, a, b) => {
                let (a, b) = (*a, *b);
                go(st, a, acc)?;
                go(st, b, acc)
            }
            Prop::Quant(_, _, _, body) => go(st, *body, acc),
        }
    }
    let mut acc = Vec::new();
    go(st, p, &mut acc)?;
    Ok(acc)
}

struct Inference {
    found: Vec<(Name, SortId)>,
}

impl Inference {
    /// Σ with the sorts found so far on top.
    fn ctx(&self, sign: &Sigma) -> Sigma {
        let mut s = sign.clone();
        for &(n, so) in &self.found {
            s.push(n, so);
        }
        s
    }

    fn assign(&mut self, n: Name, s: SortId) -> Result<(), Error> {
        match self.found.iter().find(|(m, _)| *m == n) {
            Some(&(_, old)) if old != s => Err(Error::ReferentConflict(n, old, s)),
            Some(_) => Ok(()),
            None => {
                self.found.push((n, s));
                Ok(())
            }
        }
    }

    fn expect(&mut self, st: &mut Store, t: TermId, s: SortId, sign: &Sigma) -> Result<(), Error> {
        match st.term_node(t)?.clone() {
            FoTerm::Sym(n) => {
                if is_referent(st, n)? {
                    self.assign(n, s)?;
                }
                Ok(())
            }
            FoTerm::App(f, a) => {
                let ctx = self.ctx(sign);
                match term_sort(st, &ctx, f) {
                    Ok(fs) => match st.sort_node(fs)?.clone() {
                        Sort::Arr(from, _) => self.expect(st, a, from, sign),
                        _ => Ok(()),
                    },
                    Err(Error::Corrupt(w)) => Err(Error::Corrupt(w)),
                    Err(_) => match term_sort(st, &ctx, a) {
                        Ok(as_) => {
                            let want = st.sort(Sort::Arr(as_, s))?;
                            self.expect(st, f, want, sign)
                        }
                        Err(Error::Corrupt(w)) => Err(Error::Corrupt(w)),
                        Err(_) => {
                            let mut refs = Vec::new();
                            referents_of_term(st, t, &mut refs)?;
                            match refs.into_iter().find(|n| !self.found.iter().any(|(m, _)| m == n)) {
                                Some(n) => Err(Error::ReferentSort(n)),
                                None => Ok(()),
                            }
                        }
                    },
                }
            }
        }
    }

    fn walk(&mut self, st: &mut Store, p: PropId, sign: &mut Sigma) -> Result<(), Error> {
        match st.prop_node(p)?.clone() {
            Prop::True | Prop::False | Prop::Sym(_) => Ok(()),
            Prop::App(q, t) => {
                self.walk(st, q, sign)?;
                let mut ctx = self.ctx(sign);
                match prop_sort(st, &mut ctx, q) {
                    Ok(qs) => match st.sort_node(qs)?.clone() {
                        Sort::Arr(from, _) => self.expect(st, t, from, sign),
                        _ => Ok(()),
                    },
                    Err(Error::Corrupt(w)) => Err(Error::Corrupt(w)),
                    Err(_) => Ok(()),
                }
            }
            Prop::Neg(q) => self.walk(st, q, sign),
            Prop::Bin(_, a, b) => {
                self.walk(st, a, sign)?;
                self.walk(st, b, sign)
            }
            Prop::Quant(_, names, s, body) => {
                let mark = sign.mark();
                for n in names {
                    sign.push(n, s);
                }
                let r = self.walk(st, body, sign);
                sign.reset(mark);
                r
            }
        }
    }
}

/// The referent environment of a statement `p` (SPEC A.6): the referents
/// given (`Some`, a sort left out inferred) or, with none given, those of
/// `p` with their inferred sorts.
pub fn referent_env(
    st: &mut Store,
    p: PropId,
    given: Option<&[(Name, Option<SortId>)]>,
    sign: &Sigma,
) -> Result<Vec<(Name, SortId)>, Error> {
    let mut inference = Inference { found: Vec::new() };
    let mut scratch = sign.clone();
    inference.walk(st, p, &mut scratch)?;
    let inferred = inference.found;
    let lookup = |n: Name| inferred.iter().find(|(m, _)| *m == n).map(|&(_, s)| s);
    let mentioned = referents_of_prop(st, p)?;
    let env: Vec<(Name, SortId)> = match given {
        None => mentioned
            .iter()
            .map(|&n| lookup(n).map(|s| (n, s)).ok_or(Error::ReferentSort(n)))
            .collect::<Result<_, _>>()?,
        Some(listed) => {
            if let Some(&n) = mentioned.iter().find(|n| !listed.iter().any(|(m, _)| m == *n)) {
                return Err(Error::ReferentUnlisted(n));
            }
            listed
                .iter()
                .map(|&(n, so)| match (so, lookup(n)) {
                    (Some(s), Some(s2)) if s == s2 => Ok((n, s)),
                    (Some(s), Some(s2)) => Err(Error::ReferentConflict(n, s, s2)),
                    (Some(s), None) | (None, Some(s)) => Ok((n, s)),
                    (None, None) => Err(Error::ReferentSort(n)),
                })
                .collect::<Result<_, _>>()?
        }
    };
    let boolean = st.sort(Sort::Prop)?;
    let set = st.sort(Sort::Set)?;
    for &(n, s) in &env {
        for sym in st.sort_symbols(s)? {
            match sign.get(sym) {
                None => return Err(Error::Undefined(sym)),
                Some(so) if so != set => return Err(Error::NotASort(sym)),
                Some(_) => {}
            }
        }
        let result = st.sort_result(s)?;
        if result == boolean || result == set {
            return Err(Error::ReferentKind(n, s));
        }
    }
    Ok(env)
}
