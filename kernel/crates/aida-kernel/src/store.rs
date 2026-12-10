//! Interned names, sorts, first-order terms and propositions (SPEC A.1).
//!
//! Every node is hash-consed in one [`Store`]: two propositions are
//! identical (SPEC A.3, `==`, bound names included) exactly when their ids
//! are equal.  Each proposition caches its free first-order names as SPEC
//! A.3 counts them (propositional symbols are not counted) and each term the
//! names it contains, which is what substitution needs.

use std::collections::HashMap;

use crate::error::Error;

/// An interned name.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Debug)]
pub struct Name(u32);

/// An interned sort.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct SortId(u32);

/// An interned first-order term.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct TermId(u32);

/// An interned proposition.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct PropId(u32);

/// A sort: `type`, `bool`, a name, `S -> T`.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum Sort {
    Set,
    Prop,
    Sym(Name),
    Arr(SortId, SortId),
}

/// A first-order term: a name, or an application `u v`.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum FoTerm {
    Sym(Name),
    App(TermId, TermId),
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Quantifier {
    Forall,
    Exists,
}

/// The binary connectives.  Conjunction and disjunction are propositions
/// only: no rule decomposes them (SPEC A.1, decision 9).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum BinOp {
    Imp,
    Minus,
    And,
    Or,
}

/// A proposition.  A quantifier binds a list of names of one sort.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum Prop {
    True,
    False,
    Sym(Name),
    App(PropId, TermId),
    Neg(PropId),
    Bin(BinOp, PropId, PropId),
    Quant(Quantifier, Vec<Name>, SortId, PropId),
}

/// The interning store.  Ids from one store mean nothing in another; a
/// look-up of a foreign id is an [`Error::Corrupt`], never a panic.
#[derive(Default)]
pub struct Store {
    names: Vec<String>,
    name_ids: HashMap<String, Name>,
    sorts: Vec<Sort>,
    sort_ids: HashMap<Sort, SortId>,
    terms: Vec<FoTerm>,
    term_ids: HashMap<FoTerm, TermId>,
    /// The names of each term, sorted, without repetition.
    term_names: Vec<Vec<Name>>,
    props: Vec<Prop>,
    prop_ids: HashMap<Prop, PropId>,
    /// The free first-order names of each proposition (SPEC A.3), sorted.
    prop_free: Vec<Vec<Name>>,
    pub(crate) subst_memo: HashMap<(PropId, Name, TermId), Result<PropId, Error>>,
    /// Keep a quantifier over several names as one node, as Fellowship does: only for the
    /// emulation of Fellowship's instances (aida-elab instances.rs); never for the checker.
    keep_multi_name: bool,
}

fn index(raw: u32) -> usize {
    usize::try_from(raw).unwrap_or(usize::MAX)
}

fn next_id(len: usize) -> Result<u32, Error> {
    u32::try_from(len).map_err(|_| Error::Corrupt("store full"))
}

fn union(a: &[Name], b: &[Name]) -> Vec<Name> {
    let mut out: Vec<Name> = a.iter().chain(b.iter()).copied().collect();
    out.sort_unstable();
    out.dedup();
    out
}

impl Store {
    pub fn new() -> Self {
        Self::default()
    }

    /// A store that keeps a quantifier over several names as one node (Fellowship's reading,
    /// before D-02), for emulating Fellowship only; the checker never uses one.
    pub fn fellowship_reading() -> Self {
        Self { keep_multi_name: true, ..Self::default() }
    }

    // -- names ---------------------------------------------------------------

    pub fn name(&mut self, text: &str) -> Result<Name, Error> {
        if let Some(&n) = self.name_ids.get(text) {
            return Ok(n);
        }
        let n = Name(next_id(self.names.len())?);
        self.names.push(text.to_owned());
        self.name_ids.insert(text.to_owned(), n);
        Ok(n)
    }

    /// The name of this text, if it has been interned.
    pub fn find_name(&self, text: &str) -> Option<Name> {
        self.name_ids.get(text).copied()
    }

    pub fn text(&self, n: Name) -> Result<&str, Error> {
        self.names.get(index(n.0)).map(String::as_str).ok_or(Error::Corrupt("name"))
    }

    // -- sorts ---------------------------------------------------------------

    pub fn sort(&mut self, s: Sort) -> Result<SortId, Error> {
        if let Some(&id) = self.sort_ids.get(&s) {
            return Ok(id);
        }
        if let Sort::Arr(a, b) = &s {
            self.sort_node(*a)?;
            self.sort_node(*b)?;
        }
        let id = SortId(next_id(self.sorts.len())?);
        self.sorts.push(s.clone());
        self.sort_ids.insert(s, id);
        Ok(id)
    }

    pub fn sort_node(&self, id: SortId) -> Result<&Sort, Error> {
        self.sorts.get(index(id.0)).ok_or(Error::Corrupt("sort"))
    }

    /// The names a sort expression mentions, in the order they are checked
    /// (SPEC A.7): by first occurrence, the last one first.
    pub fn sort_symbols(&self, id: SortId) -> Result<Vec<Name>, Error> {
        let mut out = Vec::new();
        let mut stack = vec![id];
        while let Some(s) = stack.pop() {
            match self.sort_node(s)? {
                Sort::Set | Sort::Prop => {}
                Sort::Sym(n) => {
                    if !out.contains(n) {
                        out.push(*n);
                    }
                }
                Sort::Arr(a, b) => {
                    stack.push(*b);
                    stack.push(*a);
                }
            }
        }
        out.reverse();
        Ok(out)
    }

    /// The result of a sort after all arrows.
    pub fn sort_result(&self, mut id: SortId) -> Result<SortId, Error> {
        while let Sort::Arr(_, b) = self.sort_node(id)? {
            id = *b;
        }
        Ok(id)
    }

    // -- first-order terms -----------------------------------------------------

    pub fn term(&mut self, t: FoTerm) -> Result<TermId, Error> {
        if let Some(&id) = self.term_ids.get(&t) {
            return Ok(id);
        }
        let names = match &t {
            FoTerm::Sym(n) => vec![*n],
            FoTerm::App(a, b) => union(self.names_of_term(*a)?, self.names_of_term(*b)?),
        };
        let id = TermId(next_id(self.terms.len())?);
        self.terms.push(t.clone());
        self.term_names.push(names);
        self.term_ids.insert(t, id);
        Ok(id)
    }

    pub fn term_node(&self, id: TermId) -> Result<&FoTerm, Error> {
        self.terms.get(index(id.0)).ok_or(Error::Corrupt("term"))
    }

    /// The names a term contains (sorted).
    pub fn names_of_term(&self, id: TermId) -> Result<&[Name], Error> {
        self.term_names.get(index(id.0)).map(Vec::as_slice).ok_or(Error::Corrupt("term"))
    }

    // -- propositions ----------------------------------------------------------

    pub fn prop(&mut self, p: Prop) -> Result<PropId, Error> {
        // A quantifier over several names is read as nested quantifiers, one name each, the
        // last innermost (DIVERGENCES D-02, decided by the author 2026-12-09, PLAN item 37): no
        // node binds more than one name, so `forall x,y:S, A` and `forall x:S, forall y:S, A`
        // are one proposition.  The printer merges them again (print.rs).
        if let Prop::Quant(q, names, s, body) = &p {
            if names.len() > 1 && !self.keep_multi_name {
                let (q, s) = (*q, *s);
                let mut inner = *body;
                for &n in names.iter().rev() {
                    inner = self.prop(Prop::Quant(q, vec![n], s, inner))?;
                }
                return Ok(inner);
            }
        }
        if let Some(&id) = self.prop_ids.get(&p) {
            return Ok(id);
        }
        let free = match &p {
            Prop::True | Prop::False | Prop::Sym(_) => Vec::new(),
            Prop::App(q, t) => union(self.free_names(*q)?, self.names_of_term(*t)?),
            Prop::Neg(q) => self.free_names(*q)?.to_vec(),
            Prop::Bin(_, a, b) => union(self.free_names(*a)?, self.free_names(*b)?),
            Prop::Quant(_, names, s, body) => {
                self.sort_node(*s)?;
                self.free_names(*body)?.iter().filter(|n| !names.contains(n)).copied().collect()
            }
        };
        let id = PropId(next_id(self.props.len())?);
        self.props.push(p.clone());
        self.prop_free.push(free);
        self.prop_ids.insert(p, id);
        Ok(id)
    }

    pub fn prop_node(&self, id: PropId) -> Result<&Prop, Error> {
        self.props.get(index(id.0)).ok_or(Error::Corrupt("proposition"))
    }

    /// The free first-order names of a proposition (SPEC A.3: the names of
    /// its terms not bound by a quantifier; propositional symbols do not
    /// count), sorted.
    pub fn free_names(&self, id: PropId) -> Result<&[Name], Error> {
        self.prop_free.get(index(id.0)).map(Vec::as_slice).ok_or(Error::Corrupt("proposition"))
    }

    // -- shorthands --------------------------------------------------------------

    pub fn sym_term(&mut self, text: &str) -> Result<TermId, Error> {
        let n = self.name(text)?;
        self.term(FoTerm::Sym(n))
    }

    pub fn truth(&mut self) -> Result<PropId, Error> {
        self.prop(Prop::True)
    }

    pub fn falsity(&mut self) -> Result<PropId, Error> {
        self.prop(Prop::False)
    }
}
