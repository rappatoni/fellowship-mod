//! The environment's declarations (SPEC A.2, A.6, A.7): the signature,
//! the theorems and the denials, and the checks of `declare`, `deny` and
//! a statement.

use std::collections::HashMap;

use crate::error::Error;
use crate::infer::{check_boolean, check_sort, Sigma};
use crate::store::{Name, PropId, SortId, Store};

/// `sign`, `thms` and `mox` (SPEC A.2).  A name is declared once: one already
/// in `sign`, `thms` or `mox` is refused (Name_clash; D-08, decided by the
/// author 2026-12-09), and `_`, the name for an unused binder, is never
/// declared (Affine_declared; D-06).
#[derive(Clone, Default)]
pub struct Env {
    pub sign: Sigma,
    pub thms: HashMap<Name, PropId>,
    pub mox: HashMap<Name, PropId>,
}

impl Env {
    pub fn new() -> Self {
        Self::default()
    }

    /// Whether `n` is taken: a symbol, a theorem or a denial (D-08).
    pub fn taken(&self, n: Name) -> bool {
        self.sign.contains(n) || self.thms.contains_key(&n) || self.mox.contains_key(&n)
    }

    /// A new name: not `_` (D-06), not taken (D-08).
    fn new_name(&self, st: &Store, n: Name) -> Result<(), Error> {
        if st.find_name("_") == Some(n) {
            return Err(Error::AffineDeclared);
        }
        if self.taken(n) {
            return Err(Error::NameClash(vec![n]));
        }
        Ok(())
    }

    /// `declare x1,..,xn : S.` (SPEC A.7): every name of `S`, from the last
    /// to the first occurring, must be a sort, that is, declared of sort
    /// `type` (D-05: only inhabitable kinds are sorts); then no `xi` may be
    /// `_` or taken (the first one is reported).
    pub fn declare_sorts(&mut self, st: &mut Store, names: &[Name], s: SortId) -> Result<(), Error> {
        check_sort(st, &self.sign, s)?;
        for &n in names {
            self.new_name(st, n)?;
        }
        let mut seen = Vec::with_capacity(names.len());
        for &n in names {
            if seen.contains(&n) {
                return Err(Error::NameClash(vec![n]));
            }
            seen.push(n);
        }
        for &n in names {
            self.sign.push(n, s);
        }
        Ok(())
    }

    /// `declare a : (P).`: `P` must be a proposition; `a` enters `thms`.
    pub fn declare_axiom(&mut self, st: &mut Store, name: Name, p: PropId) -> Result<(), Error> {
        self.new_name(st, name)?;
        check_boolean(st, &mut self.sign, p)?;
        self.thms.insert(name, p);
        Ok(())
    }

    /// `deny d : (P).`: `P` must be a proposition; `d` enters `mox`.
    pub fn deny(&mut self, st: &mut Store, name: Name, p: PropId) -> Result<(), Error> {
        self.new_name(st, name)?;
        check_boolean(st, &mut self.sign, p)?;
        self.mox.insert(name, p);
        Ok(())
    }

    /// A statement `P` with its referent environment `refs` (inferred by
    /// the reader, SPEC A.6): `P` must be a proposition under `sign`
    /// extended by `refs`.
    pub fn check_statement(&mut self, st: &mut Store, p: PropId, refs: &[(Name, SortId)]) -> Result<(), Error> {
        let mark = self.sign.mark();
        for &(n, s) in refs {
            self.sign.push(n, s);
        }
        let r = check_boolean(st, &mut self.sign, p);
        self.sign.reset(mark);
        r
    }
}
