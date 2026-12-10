//! A certificate's statement as a TPTP problem in TFF (kernel/PLAN.md §7, the audit's
//! Vampire leg): the sorts, the symbols with their types, every declared axiom, every
//! denial as a negated axiom, and the statement as the conjecture (`~P` for an
//! antitheorem); `A - B` is written `A & ~B`, as the plan has it, in the problem file
//! only.  With `axioms_only` the conjecture is left out: Vampire then looks for a
//! contradiction among the axioms (G0 amendment 1: if they are refutable, the check gives
//! no information).  A closed certificate (close.rs) has no site and no referent.
//!
//! Names are prefixed so that every TPTP word is legal: sorts `s_`, constants and
//! functions `f_`, propositions and predicates `p_`, axioms `ax_`/`den_`, bound
//! variables `X<k>_`.  A problem that is not first-order is refused with the reason: a
//! symbol whose sort takes or returns a proposition, a sort or a function (beyond the
//! result of a predicate), or a quantifier over anything but a declared sort.

use std::collections::HashMap;
use std::fmt::Write as _;

use aida_kernel::{BinOp, FoTerm, Name, Prop, PropId, Quantifier, Side, Sort, SortId, Store, TermId};

use crate::cert::load;
use crate::root::Origin;
use crate::{parse_command, Arg};

type R<T> = Result<T, String>;

fn word(text: &str) -> String {
    text.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect()
}

/// What a declared name is in the problem.
#[derive(Clone)]
enum Symbol {
    Sort,
    /// arity and result: `None` a proposition (`$o`), `Some(s)` a term of sort `s`
    Typed(Vec<Name>, Option<Name>),
}

struct Writer<'a> {
    st: &'a Store,
    symbols: HashMap<Name, Symbol>,
    bound: Vec<(Name, String)>,
    counter: usize,
}

fn text(st: &Store, n: Name) -> R<String> {
    st.text(n).map(str::to_owned).map_err(|e| format!("{e:?}"))
}

impl Writer<'_> {
    fn sort_name(&self, s: SortId) -> R<Option<Name>> {
        match self.st.sort_node(s).map_err(|e| format!("{e:?}"))? {
            Sort::Sym(n) if matches!(self.symbols.get(n), Some(Symbol::Sort)) => Ok(Some(*n)),
            _ => Ok(None),
        }
    }

    /// The TPTP type of a declared symbol, or why it is not first-order.
    fn classify(&self, n: Name, s: SortId) -> R<Symbol> {
        let mut args = Vec::new();
        let mut cur = s;
        loop {
            match self.st.sort_node(cur).map_err(|e| format!("{e:?}"))?.clone() {
                Sort::Set if args.is_empty() => return Ok(Symbol::Sort),
                Sort::Prop => return Ok(Symbol::Typed(args, None)),
                Sort::Sym(_) => {
                    return match self.sort_name(cur)? {
                        Some(r) => Ok(Symbol::Typed(args, Some(r))),
                        None => {
                            Err(format!("not first-order: {} has a sort that is no declared sort", text(self.st, n)?))
                        }
                    }
                }
                Sort::Arr(a, b) => match self.sort_name(a)? {
                    Some(a) => {
                        args.push(a);
                        cur = b;
                    }
                    None => {
                        return Err(format!(
                            "not first-order: {} takes an argument of a higher sort",
                            text(self.st, n)?
                        ))
                    }
                },
                Sort::Set => return Err(format!("not first-order: {} returns a sort", text(self.st, n)?)),
            }
        }
    }

    fn signature(&self, n: Name) -> R<String> {
        let name = word(&text(self.st, n)?);
        Ok(match self.symbols.get(&n) {
            Some(Symbol::Sort) => format!("tff(s_{name}_type, type, s_{name}: $tType)."),
            Some(Symbol::Typed(args, result)) => {
                let result = match result {
                    None => "$o".to_owned(),
                    Some(r) => format!("s_{}", word(&text(self.st, *r)?)),
                };
                let prefix = if matches!(self.symbols.get(&n), Some(Symbol::Typed(_, None))) { "p" } else { "f" };
                let args: R<Vec<String>> =
                    args.iter().map(|a| Ok(format!("s_{}", word(&text(self.st, *a)?)))).collect();
                let args = args?;
                let ty = match args.len() {
                    0 => result,
                    1 => format!("{} > {result}", args.join("")),
                    _ => format!("({}) > {result}", args.join(" * ")),
                };
                format!("tff({prefix}_{name}_type, type, {prefix}_{name}: {ty}).")
            }
            None => return Err(format!("undeclared {name}")),
        })
    }

    fn term(&self, t: TermId) -> R<String> {
        let mut args = Vec::new();
        let mut cur = t;
        while let FoTerm::App(f, a) = self.st.term_node(cur).map_err(|e| format!("{e:?}"))? {
            args.push(*a);
            cur = *f;
        }
        let FoTerm::Sym(head) = self.st.term_node(cur).map_err(|e| format!("{e:?}"))? else {
            return Err("no head".into());
        };
        if let Some((_, v)) = self.bound.iter().rev().find(|(n, _)| n == head) {
            return if args.is_empty() { Ok(v.clone()) } else { Err("not first-order: a variable applied".into()) };
        }
        let name = format!("f_{}", word(&text(self.st, *head)?));
        if args.is_empty() {
            return Ok(name);
        }
        let args: R<Vec<String>> = args.iter().rev().map(|a| self.term(*a)).collect();
        Ok(format!("{name}({})", args?.join(", ")))
    }

    fn prop(&mut self, p: PropId) -> R<String> {
        Ok(match self.st.prop_node(p).map_err(|e| format!("{e:?}"))?.clone() {
            Prop::True => "$true".into(),
            Prop::False => "$false".into(),
            Prop::Sym(n) => format!("p_{}", word(&text(self.st, n)?)),
            Prop::App(..) => {
                let mut args = Vec::new();
                let mut cur = p;
                while let Prop::App(q, a) = self.st.prop_node(cur).map_err(|e| format!("{e:?}"))? {
                    args.push(*a);
                    cur = *q;
                }
                let Prop::Sym(head) = self.st.prop_node(cur).map_err(|e| format!("{e:?}"))? else {
                    return Err("not first-order: a compound predicate".into());
                };
                let args: R<Vec<String>> = args.iter().rev().map(|a| self.term(*a)).collect();
                format!("p_{}({})", word(&text(self.st, *head)?), args?.join(", "))
            }
            Prop::Neg(a) => format!("~ ({})", self.prop(a)?),
            Prop::Bin(op, a, b) => {
                let (a, b) = (self.prop(a)?, self.prop(b)?);
                match op {
                    BinOp::Imp => format!("({a} => {b})"),
                    BinOp::Minus => format!("({a} & ~ ({b}))"),
                    BinOp::And => format!("({a} & {b})"),
                    BinOp::Or => format!("({a} | {b})"),
                }
            }
            Prop::Quant(q, names, s, body) => {
                let Some(sort) = self.sort_name(s)? else {
                    return Err("not first-order: a quantifier over a proposition, a function or a sort".into());
                };
                let sort = format!("s_{}", word(&text(self.st, sort)?));
                let mark = self.bound.len();
                let mut vars = Vec::new();
                for n in names {
                    self.counter += 1;
                    let v = format!("X{}_{}", self.counter, word(&text(self.st, n)?));
                    vars.push(format!("{v}: {sort}"));
                    self.bound.push((n, v));
                }
                let body = self.prop(body)?;
                self.bound.truncate(mark);
                let q = match q {
                    Quantifier::Forall => "!",
                    Quantifier::Exists => "?",
                };
                format!("({q} [{}] : {body})", vars.join(", "))
            }
        })
    }
}

/// The TPTP problem of a certificate (module comment).
pub fn tptp_problem(text_in: &str, fallback_origin: Origin, axioms_only: bool) -> R<String> {
    let loaded = load(text_in, fallback_origin)?;
    let (data, mut st, env, header) = (loaded.data, loaded.st, loaded.env, loaded.header);
    if !header.refs.is_empty() {
        return Err("the statement has discourse referents: close the certificate first".into());
    }
    // the declarations in order, read again for the names of the signature
    let mut order: Vec<(Name, SortId)> = Vec::new();
    for line in &data.declarations {
        if let Ok(c) = parse_command(&mut st, line) {
            if let (true, [Arg::LabeledSort(names, s)]) = (c.verb == "declare", c.args.as_slice()) {
                order.extend(names.iter().map(|&n| (n, *s)));
            }
        }
    }
    let mut w = Writer { st: &st, symbols: HashMap::new(), bound: Vec::new(), counter: 0 };
    let mut out = String::new();
    let _ = writeln!(out, "% {} (aida-kernel tptp; kernel/PLAN.md §7)", data.get("id")?);
    for &(n, s) in &order {
        let symbol = w.classify(n, s)?;
        w.symbols.insert(n, symbol);
        let _ = writeln!(out, "{}", w.signature(n)?);
    }
    let mut thms: Vec<(String, PropId)> =
        env.thms.iter().map(|(&n, &p)| (st.text(n).map(word).unwrap_or_default(), p)).collect();
    thms.sort_by(|a, b| a.0.cmp(&b.0));
    for (name, p) in thms {
        let _ = writeln!(out, "tff(ax_{name}, axiom, {}).", w.prop(p)?);
    }
    let mut mox: Vec<(String, PropId)> =
        env.mox.iter().map(|(&n, &p)| (st.text(n).map(word).unwrap_or_default(), p)).collect();
    mox.sort_by(|a, b| a.0.cmp(&b.0));
    for (name, p) in mox {
        let _ = writeln!(out, "tff(den_{name}, axiom, ~ ({})).", w.prop(p)?);
    }
    if !axioms_only {
        let goal = w.prop(header.prop)?;
        let goal = if header.side == Side::Left { format!("~ ({goal})") } else { goal };
        let _ = writeln!(out, "tff(statement, conjecture, {goal}).");
    }
    Ok(out)
}
