//! Sort inference (SPEC A.3): the sort of a first-order term or a
//! proposition under Σ, or the first error met.

use std::collections::HashMap;

use crate::error::Error;
use crate::store::{FoTerm, Name, Prop, PropId, Sort, SortId, Store, TermId};

/// A map from names to sorts with scopes: `sign` extended by the variables
/// in scope.  [`Sigma::mark`] and [`Sigma::reset`] open and close a scope.
#[derive(Clone, Default)]
pub struct Sigma {
    map: HashMap<Name, SortId>,
    undo: Vec<(Name, Option<SortId>)>,
}

impl Sigma {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get(&self, n: Name) -> Option<SortId> {
        self.map.get(&n).copied()
    }

    pub fn contains(&self, n: Name) -> bool {
        self.map.contains_key(&n)
    }

    /// Maps `n` to `s`, shadowing an earlier entry until the scope closes.
    pub fn push(&mut self, n: Name, s: SortId) {
        let old = self.map.insert(n, s);
        self.undo.push((n, old));
    }

    pub fn mark(&self) -> usize {
        self.undo.len()
    }

    pub fn reset(&mut self, mark: usize) {
        while self.undo.len() > mark {
            if let Some((n, old)) = self.undo.pop() {
                match old {
                    Some(s) => {
                        self.map.insert(n, s);
                    }
                    None => {
                        self.map.remove(&n);
                    }
                }
            }
        }
    }
}

/// The sort of a first-order term under Σ.
pub fn term_sort(st: &mut Store, sigma: &Sigma, t: TermId) -> Result<SortId, Error> {
    match st.term_node(t)?.clone() {
        FoTerm::Sym(n) => sigma.get(n).ok_or(Error::Undefined(n)),
        FoTerm::App(f, a) => {
            let fs = term_sort(st, sigma, f)?;
            match st.sort_node(fs)?.clone() {
                Sort::Arr(from, to) => {
                    let as_ = term_sort(st, sigma, a)?;
                    if as_ == from {
                        Ok(to)
                    } else {
                        Err(Error::FunApplyErr(f, fs, a, as_))
                    }
                }
                _ => Err(Error::NotAFun(f, fs)),
            }
        }
    }
}

/// The sort of a proposition under Σ (whatever it is: only the context
/// asks for `bool`).
pub fn prop_sort(st: &mut Store, sigma: &mut Sigma, p: PropId) -> Result<SortId, Error> {
    let boolean = st.sort(Sort::Prop)?;
    match st.prop_node(p)?.clone() {
        Prop::True | Prop::False => Ok(boolean),
        Prop::Sym(n) => sigma.get(n).ok_or(Error::Undefined(n)),
        Prop::App(q, t) => {
            let qs = prop_sort(st, sigma, q)?;
            match st.sort_node(qs)?.clone() {
                Sort::Arr(from, to) => {
                    let ts = term_sort(st, sigma, t)?;
                    if ts == from {
                        Ok(to)
                    } else {
                        Err(Error::PredApplyErr(q, qs, t, ts))
                    }
                }
                _ => Err(Error::NotAPred(q, qs)),
            }
        }
        Prop::Neg(q) => expect_bool(st, sigma, q, boolean),
        Prop::Bin(_, a, b) => {
            expect_bool(st, sigma, a, boolean)?;
            expect_bool(st, sigma, b, boolean)
        }
        Prop::Quant(_, names, s, body) => {
            quantifier_sort(st, sigma, &names, s)?;
            let mark = sigma.mark();
            for n in names {
                sigma.push(n, s);
            }
            let r = expect_bool(st, sigma, body, boolean);
            sigma.reset(mark);
            r
        }
    }
}

fn expect_bool(st: &mut Store, sigma: &mut Sigma, p: PropId, boolean: SortId) -> Result<SortId, Error> {
    let s = prop_sort(st, sigma, p)?;
    if s == boolean {
        Ok(s)
    } else {
        Err(Error::PropKind(p, s))
    }
}

/// A proposition where one is required (a statement, an axiom, a denial, a
/// cut formula): its sort must be `bool`.
pub fn check_boolean(st: &mut Store, sigma: &mut Sigma, p: PropId) -> Result<(), Error> {
    let boolean = st.sort(Sort::Prop)?;
    expect_bool(st, sigma, p, boolean).map(|_| ())
}

/// A sort expression (SPEC A.7; D-05, decided by the author 2026-12-09): each
/// name in it, from the last to the first occurring, is declared of sort
/// `type`; only inhabitable kinds are sorts.  `bool` itself is written as
/// `bool`, never as a name.
pub fn check_sort(st: &mut Store, sigma: &Sigma, s: SortId) -> Result<(), Error> {
    let boolean = st.sort(Sort::Prop)?;
    let set = st.sort(Sort::Set)?;
    for sym in st.sort_symbols(s)? {
        match sigma.get(sym) {
            None => return Err(Error::Undefined(sym)),
            Some(so) if so == boolean => return Err(Error::PropNotSort(sym)),
            Some(so) if so != set => return Err(Error::NotASort(sym)),
            Some(_) => {}
        }
    }
    Ok(())
}

/// Whether a quantifier over the sort `s` is first-order: its result is neither `bool` nor
/// `type` (D-20, decided by the author 2026-12-08 and 2026-12-09: the calculus is first-order, so
/// no quantifier over propositions, predicates, sorts or families of sorts is written at all).
/// The one test of the environment, the checker's quantifier rules and the step engine.
pub fn first_order_quantifier(st: &Store, s: SortId) -> Result<bool, Error> {
    let result = st.sort_result(s)?;
    Ok(!matches!(st.sort_node(result)?, Sort::Prop | Sort::Set))
}

/// A quantifier's sort: a sort (D-05) over which the quantifier is first-order
/// ([`first_order_quantifier`]), else Predicate_variable(its first name).
fn quantifier_sort(st: &mut Store, sigma: &Sigma, names: &[Name], s: SortId) -> Result<(), Error> {
    if !first_order_quantifier(st, s)? {
        let first = names.first().copied().ok_or(Error::Corrupt("a quantifier without names"))?;
        return Err(Error::PredicateVariable(first));
    }
    check_sort(st, sigma, s)
}
