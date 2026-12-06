//! The environment's declarations (SPEC A.2, A.6, A.7): the signature,
//! the theorems and the denials, and the checks of `declare`, `deny` and
//! a statement.

use std::collections::HashMap;

use crate::error::Error;
use crate::infer::{check_boolean, Sigma};
use crate::store::{Name, PropId, Sort, SortId, Store};

/// `sign`, `thms` and `mox` (SPEC A.2).  Adding a name already present in
/// `thms` or `mox` replaces it silently (D-08).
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

    /// `declare x1,..,xn : S.` (SPEC A.7): the names of `S`, from the last
    /// to the first occurring, must be in `sign` and not of sort `bool`;
    /// then no `xi` may be in `sign` (the first taken one is reported).
    pub fn declare_sorts(&mut self, st: &mut Store, names: &[Name], s: SortId) -> Result<(), Error> {
        let boolean = st.sort(Sort::Prop)?;
        for sym in st.sort_symbols(s)? {
            match self.sign.get(sym) {
                None => return Err(Error::Undefined(sym)),
                Some(so) if so == boolean => return Err(Error::PropNotSort(sym)),
                Some(_) => {}
            }
        }
        if let Some(&taken) = names.iter().find(|n| self.sign.contains(**n)) {
            return Err(Error::NameClash(vec![taken]));
        }
        for &n in names {
            self.sign.push(n, s);
        }
        Ok(())
    }

    /// `declare a : (P).`: `P` must be a proposition; `a` enters `thms`.
    pub fn declare_axiom(&mut self, st: &mut Store, name: Name, p: PropId) -> Result<(), Error> {
        check_boolean(st, &mut self.sign, p)?;
        self.thms.insert(name, p);
        Ok(())
    }

    /// `deny d : (P).`: `P` must be a proposition; `d` enters `mox`.
    pub fn deny(&mut self, st: &mut Store, name: Name, p: PropId) -> Result<(), Error> {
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
