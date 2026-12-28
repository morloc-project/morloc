//! The dimension relations a command's input must meet (DIM-3, the data
//! level): read from the command's `dims` constraint, checked on the
//! decoded arguments before the command runs.

use crate::schema::{Schema, SerialType};
use crate::shm_types::{Array, RelPtr, RELNULL};
use std::collections::BTreeMap;

/// The magic number heading a table's Arrow block, and where in the block
/// its row count is; the runtime asserts both against its block header.
pub const TABLE_MAGIC: u32 = 0xA770DA7A;
pub const TABLE_ROWS_AT: usize = 16;

/// Resolves a relative pointer to the address it names.
pub type Resolve<'a> = &'a dyn Fn(RelPtr) -> Result<*const u8, String>;

/// Names argument `i` as a user names it, given the record field its path
/// starts at, and returns the leading part of a location the name says.
pub type Label<'a> = &'a dyn Fn(usize, Option<&str>) -> (String, String);

enum Step {
    Each,
    Field(usize),
    Some,
    /// Into the arguments of a `data` value of this constructor.
    Arm(usize),
}

struct Bind {
    var: usize,
    arg: usize,
    path: Vec<Step>,
    value: bool,
    /// For a newtype header's value (DIM-9): what the value is, and the
    /// number of trailing path steps inside the header.
    header: Option<(String, usize)>,
}

struct Cond {
    expr: Vec<String>,
    text: String,
    /// The variable a length binds that must equal `expr`; with none,
    /// `expr` must be non-negative.
    len: Option<usize>,
    /// A number the variable `len` names must be a multiple of, in place
    /// of `expr`.
    multiple: Option<i128>,
    /// A variable no slot binds, whose value is the one that makes `expr`
    /// equal `len`'s value; `expr` never decreases as it grows.
    root: Option<usize>,
}

/// Why a check failed: the input breaks a relation, or the program does
/// not match its own constraint.
#[derive(Debug)]
pub enum DimsError {
    Input(String),
    Internal(String),
}

impl std::fmt::Display for DimsError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            DimsError::Input(m) | DimsError::Internal(m) => f.write_str(m),
        }
    }
}

pub struct Dims {
    name: String,
    vars: Vec<String>,
    bind: Vec<Bind>,
    conds: Vec<Cond>,
    /// Relations each value found at a path must meet alone.
    each: Vec<Each>,
}

struct Each {
    arg: usize,
    path: Vec<Step>,
    dims: Dims,
}

/// The value of an argument that a contract is checked on: the indices that
/// reach it, and the argument's own first field on the way.
struct Within<'a> {
    at: &'a str,
    field: Option<&'a str>,
}

fn parse_path(v: Option<&serde_json::Value>) -> Option<Vec<Step>> {
    v?.as_array()?
        .iter()
        .map(|s| match s.as_str()? {
            "*" => Some(Step::Each),
            "?" => Some(Step::Some),
            s => {
                let k = s.get(1..)?.parse().ok()?;
                match s.get(..1)? {
                    "f" => Some(Step::Field(k)),
                    "a" => Some(Step::Arm(k)),
                    _ => None,
                }
            }
        })
        .collect()
}

fn first_field<'a>(path: &[Step], schema: &'a Schema) -> Option<&'a str> {
    match (path.first(), schema.serial_type) {
        (Some(Step::Field(k)), SerialType::Map) => schema.keys.get(*k).map(String::as_str),
        _ => None,
    }
}

impl Dims {
    /// Read the value of command `cmd`'s `dims` constraint.
    pub fn parse(v: &serde_json::Value, cmd: &str) -> Result<Dims, String> {
        let bad = || format!("malformed dims constraint in command '{}'", cmd);
        let strs = |k: &str| -> Result<Vec<String>, String> {
            v.get(k)
                .and_then(|x| x.as_array())
                .ok_or_else(bad)?
                .iter()
                .map(|x| x.as_str().map(str::to_string).ok_or_else(bad))
                .collect()
        };
        let vars = strs("vars")?;
        let mut bind = Vec::new();
        for b in v.get("bind").and_then(|x| x.as_array()).ok_or_else(bad)? {
            let num = |k: &str| b.get(k).and_then(|x| x.as_u64()).map(|x| x as usize).ok_or_else(bad);
            let path = parse_path(b.get("path")).ok_or_else(bad)?;
            let var = num("var")?;
            if var >= vars.len() {
                return Err(bad());
            }
            let header = match b.get("header") {
                None => None,
                Some(h) => {
                    let desc = h.get("desc").and_then(|x| x.as_str()).ok_or_else(bad)?;
                    let depth = h.get("depth").and_then(|x| x.as_u64()).ok_or_else(bad)? as usize;
                    if depth > path.len() {
                        return Err(bad());
                    }
                    Some((desc.to_string(), depth))
                }
            };
            bind.push(Bind {
                var,
                arg: num("arg")?,
                path,
                value: b.get("of").and_then(|x| x.as_str()) == Some("value"),
                header,
            });
        }
        let mut conds = Vec::new();
        for c in v.get("conds").and_then(|x| x.as_array()).ok_or_else(bad)? {
            let expr = c
                .get("expr")
                .and_then(|x| x.as_array())
                .ok_or_else(bad)?
                .iter()
                .map(|x| x.as_str().map(str::to_string).ok_or_else(bad))
                .collect::<Result<_, _>>()?;
            let text = c.get("text").and_then(|x| x.as_str()).ok_or_else(bad)?.to_string();
            let len = match c.get("len") {
                None => None,
                Some(x) => Some(x.as_u64().map(|k| k as usize).filter(|k| *k < vars.len()).ok_or_else(bad)?),
            };
            let multiple = match c.get("multiple") {
                None => None,
                Some(x) => Some(x.as_i64().filter(|m| *m > 0 && len.is_some()).ok_or_else(bad)? as i128),
            };
            let root = match c.get("root") {
                None => None,
                Some(x) => Some(x.as_u64().map(|k| k as usize).filter(|k| *k < vars.len() && len.is_some()).ok_or_else(bad)?),
            };
            conds.push(Cond { expr, text, len, multiple, root });
        }
        let name = v.get("name").and_then(|x| x.as_str()).unwrap_or(cmd).to_string();
        let mut each = Vec::new();
        if let Some(x) = v.get("each") {
            for e in x.as_array().ok_or_else(bad)? {
                each.push(Each {
                    arg: e.get("arg").and_then(|x| x.as_u64()).ok_or_else(bad)? as usize,
                    path: parse_path(e.get("path")).ok_or_else(bad)?,
                    dims: Dims::parse(e, cmd)?,
                });
            }
        }
        Ok(Dims { name, vars, bind, conds, each })
    }

    /// A variable as the signature writes it; one a length expression
    /// binds is named for the expression.
    fn var_name(&self, k: usize) -> &str {
        let v = &self.vars[k];
        v.strip_prefix('#').unwrap_or(v)
    }

    /// The arguments the relations read.
    pub fn args(&self) -> impl Iterator<Item = usize> + '_ {
        self.bind.iter().map(|b| b.arg).chain(self.each.iter().map(|e| e.arg))
    }

    /// Check the relations on the decoded arguments: `args[i]` is
    /// argument `i`'s value and schema, or `None` if no binding reads it.
    ///
    /// # Safety
    /// Each pointer heads a value laid out by its schema.
    pub unsafe fn check(
        &self,
        args: &[Option<(*const u8, &Schema)>],
        label: Label,
        resolve: Resolve,
    ) -> Result<(), DimsError> {
        self.check_in(args, None, label, resolve)?;
        for e in &self.each {
            let Some(Some((ptr, schema))) = args.get(e.arg) else {
                return Err(self.not_decoded(e.arg));
            };
            let field = first_field(&e.path, schema);
            let mut holds = true;
            visit(*ptr, schema, &e.path, At::Unsaid, resolve, &mut |p, s, _| {
                holds = holds && e.dims.plainly_holds(p, s, resolve)?;
                Ok(())
            })?;
            if holds {
                continue;
            }
            visit(*ptr, schema, &e.path, At::Said(String::new()), resolve, &mut |p, s, at| {
                let mut own = vec![None; e.arg + 1];
                own[e.arg] = Some((p, s));
                e.dims.check_in(&own, Some(Within { at: &at.text(), field }), label, resolve)
            })?;
        }
        Ok(())
    }

    fn not_decoded(&self, arg: usize) -> DimsError {
        DimsError::Internal(format!("internal error: argument #{} of '{}' was not decoded", arg, self.name))
    }

    /// Whether the relations are only shared values and hold in the value at
    /// `ptr`; `false` leaves the answer to `check_in`.
    unsafe fn plainly_holds(&self, ptr: *const u8, schema: &Schema, resolve: Resolve) -> Result<bool, DimsError> {
        if !self.conds.is_empty() {
            return Ok(false);
        }
        let mut found: Vec<Option<i128>> = vec![None; self.vars.len()];
        let mut same = true;
        for b in &self.bind {
            visit(ptr, schema, &b.path, At::Unsaid, resolve, &mut |p, s, _| {
                let v = leaf(p, s, b.value, resolve)?;
                same &= *found[b.var].get_or_insert(v) == v;
                Ok(())
            })?;
        }
        Ok(same)
    }

    unsafe fn check_in(
        &self,
        args: &[Option<(*const u8, &Schema)>],
        within: Option<Within>,
        label: Label,
        resolve: Resolve,
    ) -> Result<(), DimsError> {
        let mut found: Vec<Option<(i128, String)>> = vec![None; self.vars.len()];
        for b in &self.bind {
            let Some(Some((ptr, schema))) = args.get(b.arg) else {
                return Err(self.not_decoded(b.arg));
            };
            let mut out = Vec::new();
            let start = within.as_ref().map_or("", |w| w.at);
            visit(*ptr, schema, &b.path, At::Said(start.to_string()), resolve, &mut |p, s, at| {
                out.push((leaf(p, s, b.value, resolve)?, at.text()));
                Ok(())
            })?;
            let field = within.as_ref().and_then(|w| w.field).or_else(|| match start {
                "" => first_field(&b.path, schema),
                _ => None,
            });
            for (v, at) in out {
                let (what, at) = match &b.header {
                    Some((desc, depth)) => {
                        let mut at = at.as_str();
                        for _ in 0..*depth {
                            at = at.rsplit_once('.').map_or(at, |(a, _)| a);
                        }
                        (format!("the value of {} of", desc), at.to_string())
                    }
                    None if b.value => ("the value of".to_string(), at),
                    None if b.path.is_empty() && schema.serial_type == SerialType::Table => {
                        ("the row count of".to_string(), at)
                    }
                    None => ("the length of".to_string(), at),
                };
                let (name, said) = label(b.arg, field);
                let loc = format!("{} {}{}", what, name, at.strip_prefix(said.as_str()).unwrap_or(&at));
                let var = self.var_name(b.var);
                match &found[b.var] {
                    None => found[b.var] = Some((v, loc)),
                    Some((w, first)) if *w != v => {
                        return Err(DimsError::Input(format!(
                            "dimension mismatch in '{}': {} is {} from {}, but {} is {}",
                            self.name, var, w, first, loc, v
                        )))
                    }
                    Some(_) => {}
                }
            }
        }
        for c in &self.conds {
            let length = c.len.and_then(|k| found[k].as_ref());
            if c.len.is_some() && length.is_none() {
                continue;
            }
            if let (Some(r), Some((l, loc))) = (c.root, length) {
                let (l, loc) = (*l, loc.clone());
                // Without a term that grows with `r`, the expression is one
                // number, and `r` may be any natural.
                let root = match growth(&c.expr, r, &found) {
                    Growth::Grows => root_of(&c.expr, r, l, &mut found),
                    Growth::Constant(x) if x != l => Root::None,
                    _ => Root::Unknown,
                };
                match root {
                    Root::Found(u) => found[r] = Some((u, format!("from {}", loc))),
                    Root::Unknown => {}
                    Root::None => {
                        return Err(DimsError::Input(format!(
                            "dimension mismatch in '{}': {} is {}, but its type requires {} for some {}, and no {} gives {}",
                            self.name,
                            loc,
                            l,
                            c.text,
                            self.var_name(r),
                            self.var_name(r),
                            l
                        )))
                    }
                }
                continue;
            }
            if let (Some(m), Some((l, loc))) = (c.multiple, length) {
                if l % m != 0 {
                    return Err(DimsError::Input(format!(
                        "dimension mismatch in '{}': {} is {}, but its type requires {}, a multiple of {}",
                        self.name, loc, l, c.text, m
                    )));
                }
                continue;
            }
            match eval(&c.expr, &found) {
                Eval::Value(x) if length.map_or(x >= 0, |(l, _)| *l == x) => {}
                Eval::Unbound => {}
                r => {
                    let used = c.vars();
                    let why = match r {
                        Eval::DivZero => " (it divides by zero)",
                        Eval::Overflow => " (its value is out of range)",
                        _ => "",
                    };
                    let with = self.given(&used, &found);
                    return Err(DimsError::Input(match (length, r) {
                        (Some((l, loc)), Eval::Value(_)) if used.is_empty() => format!(
                            "dimension mismatch in '{}': {} is {}, but its type requires {}",
                            self.name, loc, l, c.text
                        ),
                        (Some((l, loc)), Eval::Value(x)) => format!(
                            "dimension mismatch in '{}': {} is {}, but its type requires {} = {}{}",
                            self.name,
                            loc,
                            l,
                            c.text,
                            x,
                            with
                        ),
                        (Some((l, loc)), _) => format!(
                            "dimension mismatch in '{}': {} is {}, but its type requires {}{}{}",
                            self.name, loc, l, c.text, why, with
                        ),
                        _ => format!(
                            "dimension mismatch in '{}': {} >= 0 does not hold{}{}",
                            self.name, c.text, why, with
                        ),
                    }));
                }
            }
        }
        self.fit(&mut found)
    }

    /// The values found for the variables `used`, as an error lists them.
    fn given(&self, used: &[usize], found: &[Option<(i128, String)>]) -> String {
        let given: Vec<String> = used
            .iter()
            .filter_map(|&k| found.get(k)?.as_ref().map(|(v, loc)| format!("{} = {} ({})", self.var_name(k), v, loc)))
            .collect();
        if given.is_empty() {
            String::new()
        } else {
            format!(", with {}", given.join(", "))
        }
    }

    /// A length under an empty list or an absent optional has no value. The
    /// conditions that name one hold when some natural values of all such
    /// lengths meet them together (DIM-3).
    fn fit(&self, found: &mut Vec<Option<(i128, String)>>) -> Result<(), DimsError> {
        let mut open: Vec<&Cond> =
            self.conds.iter().filter(|c| c.vars().iter().chain(&c.len).any(|&k| missing(found, k))).collect();
        open.retain(|c| !(c.len.is_none() && c.expr.len() == 1 && !c.vars().is_empty()));
        open.retain(|c| match (c.root, c.len) {
            // The search for `root` found that this equation holds without it.
            (Some(r), Some(l)) => missing(found, l) || !matches!(growth(&c.expr, r, found), Growth::Constant(_)),
            _ => true,
        });
        loop {
            if let Some(i) = (0..open.len()).find(|&i| self.is_free(i, &open, found)) {
                let least: Vec<_> = found.iter().map(|f| f.clone().or(Some((0, String::new())))).collect();
                let l = open[i].len.and_then(|l| found[l].as_ref()).map(|(v, _)| *v);
                match eval(&open[i].expr, &least) {
                    Eval::Value(x) if l.map_or(true, |l| x <= l) => {
                        open.remove(i);
                    }
                    _ => return Err(self.unfit(&open[i..i + 1], found, false)),
                }
            } else if let Some((i, r, l)) =
                open.iter().enumerate().find_map(|(i, c)| c.root_in(found).map(|(r, l)| (i, r, l)))
            {
                match root_of(&open[i].expr, r, l, found) {
                    Root::Found(u) => found[r] = Some((u, format!("from {}", open[i].text))),
                    _ => return Err(self.unfit(&open[i..i + 1], found, false)),
                }
            } else {
                break;
            }
        }
        match fits(&open, found) {
            Fit::Yes => Ok(()),
            no => {
                let alone = open.iter().position(|c| matches!(fits(&[*c], found), Fit::No));
                let shown = alone.map_or(&open[..], |i| &open[i..i + 1]);
                Err(self.unfit(shown, found, matches!(no, Fit::Unclear)))
            }
        }
    }

    /// Whether equation `i` of `open` only sums and multiplies naturals and
    /// can then be met whatever the others need: it gives a missing length
    /// its value, or it shares no missing variable and adds one to the
    /// rest, so that every value from its least on is met.
    fn is_free(&self, i: usize, open: &[&Cond], found: &[Option<(i128, String)>]) -> bool {
        let c = open[i];
        let alone = |k: usize| !open.iter().enumerate().any(|(j, o)| j != i && o.names(k));
        let Some(l) = c.len.filter(|_| c.multiple.is_none() && c.never_negative(found)) else {
            return false;
        };
        if missing(found, l) {
            return !c.vars().contains(&l) && alone(l);
        }
        c.addends().iter().any(|&k| missing(found, k)) && c.vars().iter().all(|&k| !missing(found, k) || alone(k))
    }

    fn unfit(&self, conds: &[&Cond], found: &[Option<(i128, String)>], unclear: bool) -> DimsError {
        let mut used: Vec<usize> = conds.iter().flat_map(|c| c.vars().into_iter().chain(c.len)).collect();
        used.sort();
        used.dedup();
        let names: Vec<&str> = used.iter().filter(|&&k| missing(found, k)).map(|&k| self.var_name(k)).collect();
        let texts: Vec<String> = conds
            .iter()
            .map(|c| match (c.len, c.multiple) {
                (None, _) => format!("{} >= 0", c.text),
                (Some(l), Some(m)) => format!("{} a multiple of {}", self.var_name(l), m),
                (Some(l), None) => match &found[l] {
                    Some((v, loc)) => format!("{} = {} ({})", c.text, v, loc),
                    None if self.var_name(l) == c.text => format!("{} >= 0", c.text),
                    None => format!("{} = {}", c.text, self.var_name(l)),
                },
            })
            .collect();
        let mut known: Vec<usize> = conds.iter().flat_map(|c| c.vars()).collect();
        known.sort();
        known.dedup();
        DimsError::Input(format!(
            "dimension mismatch in '{}': the input gives no value of {}, and {} {}{}",
            self.name,
            names.join(" or "),
            if unclear { "this program cannot tell whether one meets" } else { "none meets" },
            texts.join(" and "),
            self.given(&known, found)
        ))
    }
}

fn missing(found: &[Option<(i128, String)>], k: usize) -> bool {
    found.get(k).is_some_and(|f| f.is_none())
}

impl Cond {
    /// The variables of the expression, each once.
    fn vars(&self) -> Vec<usize> {
        let mut used: Vec<usize> =
            self.expr.iter().filter_map(|t| t.strip_prefix('v').and_then(|k| k.parse().ok())).collect();
        used.sort();
        used.dedup();
        used
    }

    /// The variables the expression names once, as a term added to the rest.
    fn addends(&self) -> Vec<usize> {
        let mut stack: Vec<Vec<usize>> = Vec::new();
        for t in &self.expr {
            if let Some(k) = t.strip_prefix('v').and_then(|k| k.parse().ok()) {
                stack.push(vec![k]);
            } else if matches!(t.as_str(), "+" | "-" | "*" | "/") {
                let (b, a) = (stack.pop().unwrap_or_default(), stack.pop().unwrap_or_default());
                stack.push(if t == "+" { [a, b].concat() } else { Vec::new() });
            } else {
                stack.push(Vec::new());
            }
        }
        let once = |k: &usize| {
            let name = format!("v{}", k);
            self.expr.iter().filter(|t| **t == name).count() == 1
        };
        stack.pop().unwrap_or_default().into_iter().filter(once).collect()
    }

    fn names(&self, k: usize) -> bool {
        self.len == Some(k) || self.vars().contains(&k)
    }

    /// Whether the expression only adds and multiplies naturals.
    fn never_negative(&self, found: &[Option<(i128, String)>]) -> bool {
        !self.expr.iter().any(|t| t.starts_with('-') || t == "/")
            && self.vars().iter().all(|&k| !matches!(&found[k], Some((v, _)) if *v < 0))
    }

    /// The one missing variable of an equation that is not linear in it but
    /// grows with it, and the value the equation must have.
    fn root_in(&self, found: &[Option<(i128, String)>]) -> Option<(usize, i128)> {
        let (l, _) = found[self.len?].as_ref()?;
        let open: Vec<usize> = self.vars().into_iter().filter(|&k| missing(found, k)).collect();
        match open[..] {
            [r] if self.multiple.is_none()
                && matches!(growth(&self.expr, r, found), Growth::Grows)
                && matches!(linear(&self.expr, found, &mut found.len(), &mut Vec::new()), Err(Fit::Unclear)) =>
            {
                Some((r, *l))
            }
            _ => None,
        }
    }
}

/// How an expression changes with one variable, the others known.
enum Growth {
    Constant(i128),
    /// It is a natural, at least the variable, and larger at each larger
    /// value of it.
    Grows,
    Other,
}

fn growth(expr: &[String], r: usize, found: &[Option<(i128, String)>]) -> Growth {
    use Growth::*;
    let mut stack = Vec::new();
    for t in expr {
        if let Some(k) = t.strip_prefix('v').and_then(|k| k.parse::<usize>().ok()) {
            stack.push(match found.get(k) {
                Some(Some((v, _))) => Constant(*v),
                _ if k == r => Grows,
                _ => Other,
            });
            continue;
        }
        if let Ok(n) = t.parse::<i128>() {
            stack.push(Constant(n));
            continue;
        }
        let (Some(b), Some(a)) = (stack.pop(), stack.pop()) else {
            return Other;
        };
        stack.push(match (t.as_str(), a, b) {
            ("+", Constant(x), Constant(y)) => x.checked_add(y).map_or(Other, Constant),
            ("-", Constant(x), Constant(y)) => x.checked_sub(y).map_or(Other, Constant),
            ("*", Constant(x), Constant(y)) => x.checked_mul(y).map_or(Other, Constant),
            ("/", Constant(x), Constant(y)) if x >= 0 && y > 0 => Constant(x / y),
            ("*", Constant(0), Grows) | ("*", Grows, Constant(0)) => Constant(0),
            ("+", Constant(x), Grows) | ("+", Grows, Constant(x)) if x >= 0 => Grows,
            ("*", Constant(x), Grows) | ("*", Grows, Constant(x)) if x > 0 => Grows,
            ("+" | "*", Grows, Grows) => Grows,
            _ => Other,
        });
    }
    stack.pop().unwrap_or(Other)
}

enum Fit {
    Yes,
    No,
    /// Outside the forms `fits` decides; the compiler refuses to build a
    /// command that can meet one.
    Unclear,
}

/// A sum `k + c1 * x1 + ...` over missing variables, no `c` zero.
#[derive(Clone, Default)]
struct Linear {
    k: i128,
    c: BTreeMap<usize, i128>,
}

impl Linear {
    fn constant(k: i128) -> Linear {
        Linear { k, c: BTreeMap::new() }
    }

    fn var(v: usize) -> Linear {
        Linear { k: 0, c: BTreeMap::from([(v, 1)]) }
    }

    /// `a * self + b * other`.
    fn combine(&self, a: i128, other: &Linear, b: i128) -> Result<Linear, Fit> {
        let term = |x: i128, y: i128| {
            x.checked_mul(a).and_then(|x| y.checked_mul(b).and_then(|y| x.checked_add(y))).ok_or(Fit::Unclear)
        };
        let mut c = BTreeMap::new();
        for v in self.c.keys().chain(other.c.keys()) {
            let x = term(self.c.get(v).copied().unwrap_or(0), other.c.get(v).copied().unwrap_or(0))?;
            if x != 0 {
                c.insert(*v, x);
            }
        }
        Ok(Linear { k: term(self.k, other.k)?, c })
    }
}

/// An expression as a sum over the missing variables. A quotient `x / d` of
/// one becomes a variable of its own, numbered from `next`, with rows
/// (each `>= 0`) that hold it to `d * q <= x < d * q + d` and `x >= 0`.
fn linear(
    expr: &[String],
    found: &[Option<(i128, String)>],
    next: &mut usize,
    rows: &mut Vec<Linear>,
) -> Result<Linear, Fit> {
    // None is a product of missing variables, which only a factor 0 removes.
    let mut stack: Vec<Option<Linear>> = Vec::new();
    for t in expr {
        if let Some(k) = t.strip_prefix('v').and_then(|k| k.parse::<usize>().ok()) {
            stack.push(Some(match found.get(k) {
                Some(Some((v, _))) => Linear::constant(*v),
                _ => Linear::var(k),
            }));
            continue;
        }
        if let Ok(n) = t.parse::<i128>() {
            stack.push(Some(Linear::constant(n)));
            continue;
        }
        let (Some(b), Some(a)) = (stack.pop(), stack.pop()) else {
            return Err(Fit::Unclear);
        };
        let zero = |x: &Option<Linear>| x.as_ref().is_some_and(|x| x.c.is_empty() && x.k == 0);
        if t == "*" && (zero(&a) || zero(&b)) {
            stack.push(Some(Linear::default()));
            continue;
        }
        let (Some(a), Some(b)) = (a, b) else {
            stack.push(None);
            continue;
        };
        stack.push(Some(match t.as_str() {
            "+" => a.combine(1, &b, 1)?,
            "-" => a.combine(1, &b, -1)?,
            "*" if a.c.is_empty() => b.combine(a.k, &Linear::default(), 0)?,
            "*" if b.c.is_empty() => a.combine(b.k, &Linear::default(), 0)?,
            "/" if b.c.is_empty() && (b.k <= 0 || a.c.is_empty() && a.k < 0) => return Err(Fit::No),
            "/" if b.c.is_empty() && a.c.is_empty() => Linear::constant(a.k / b.k),
            "/" if b.c.is_empty() => {
                let q = Linear::var(*next);
                *next += 1;
                let rest = a.combine(1, &q, -b.k)?;
                rows.push(Linear::constant(b.k - 1).combine(1, &rest, -1)?);
                rows.push(rest);
                rows.push(a);
                q
            }
            _ => {
                stack.push(None);
                continue;
            }
        }));
    }
    stack.pop().flatten().ok_or(Fit::Unclear)
}

fn fits(conds: &[&Cond], found: &[Option<(i128, String)>]) -> Fit {
    let mut next = found.len();
    let mut rows = Vec::new();
    for c in conds {
        match row(c, found, &mut next, &mut rows) {
            Ok(()) => {}
            Err(f) => return f,
        }
    }
    eliminate(rows).err().unwrap_or(Fit::Yes)
}

fn row(c: &Cond, found: &[Option<(i128, String)>], next: &mut usize, rows: &mut Vec<Linear>) -> Result<(), Fit> {
    let Some(l) = c.len else {
        let e = linear(&c.expr, found, next, rows)?;
        rows.push(e);
        return Ok(());
    };
    let len = found[l].as_ref().map_or_else(|| Linear::var(l), |(v, _)| Linear::constant(*v));
    let e = match c.multiple {
        Some(m) => {
            *next += 1;
            Linear::var(*next - 1).combine(m, &Linear::default(), 0)?
        }
        None => linear(&c.expr, found, next, rows)?,
    };
    rows.push(len.combine(1, &e, -1)?);
    rows.push(len.combine(-1, &e, 1)?);
    Ok(())
}

/// Whether some natural values of the variables make every row `>= 0`. One
/// variable at a time is removed, each time by a step that keeps the answer
/// exact over the naturals:
/// - it appears with no negative coefficient, so its rows hold once it is
///   large;
/// - it shares no row with another variable, so its bounds are numbers;
/// - each pair of a lower bound `a * x >= -l` and an upper bound
///   `b * x <= u` has `a` or `b` 1, so an integer lies between them exactly
///   when `b * l + a * u >= 0`.
///
/// The first two never make another step impossible. The third can, so each
/// variable it applies to is tried, up to `CHOICES` variables; the compiler
/// predicts these steps (DimFit.hs) and tries as many.
fn eliminate(mut rows: Vec<Linear>) -> Result<(), Fit> {
    let vars = loop {
        if rows.iter().any(|r| r.c.is_empty() && r.k < 0) {
            return Err(Fit::No);
        }
        rows.retain(|r| !r.c.is_empty());
        let mut vars: Vec<usize> = rows.iter().flat_map(|r| r.c.keys().copied()).collect();
        vars.sort();
        vars.dedup();
        if vars.is_empty() {
            return Ok(());
        }
        let Some(x) = vars.iter().copied().find(|x| {
            let mut with = rows.iter().filter(|r| r.c.contains_key(x));
            with.clone().all(|r| r.c[x] > 0) || with.all(|r| r.c.len() == 1)
        }) else {
            break vars;
        };
        let (with, rest): (Vec<Linear>, Vec<Linear>) = rows.into_iter().partition(|r| r.c.contains_key(&x));
        let (lower, upper): (Vec<Linear>, Vec<Linear>) = with.into_iter().partition(|r| r.c[&x] > 0);
        if !upper.is_empty() {
            let least = lower.iter().map(|r| -r.k.div_euclid(r.c[&x])).max().unwrap_or(0).max(0);
            let most = upper.iter().map(|r| r.k.div_euclid(-r.c[&x])).min().unwrap_or(i128::MAX);
            if least > most {
                return Err(Fit::No);
            }
        }
        rows = rest;
    };
    let tried = if vars.len() > CHOICES { 1 } else { vars.len() };
    let mut left = tried;
    for x in vars {
        let (with, rest): (Vec<Linear>, Vec<Linear>) = rows.iter().cloned().partition(|r| r.c.contains_key(&x));
        let (mut lower, upper): (Vec<Linear>, Vec<Linear>) = with.into_iter().partition(|r| r.c[&x] > 0);
        // `x` is itself a natural.
        lower.push(Linear::var(x));
        if !lower.iter().all(|l| upper.iter().all(|u| l.c[&x] == 1 || u.c[&x] == -1)) {
            continue;
        }
        let mut next = rest;
        for l in &lower {
            for u in &upper {
                next.push(l.combine(-u.c[&x], u, l.c[&x])?);
            }
        }
        match eliminate(next) {
            Err(Fit::Unclear) => {}
            answer => return answer,
        }
        left -= 1;
        if left == 0 {
            break;
        }
    }
    Err(Fit::Unclear)
}

const CHOICES: usize = 6;

enum Root {
    Found(i128),
    /// No natural gives the target.
    None,
    /// The search cannot run: another variable has no value, or the
    /// target is negative, which a condition of its own reports.
    Unknown,
}

/// The natural `u` for which `expr`, with variable `r` set to `u`, is
/// `target`, found by bisection over `0..=target`, which holds it when
/// `expr` never decreases in `u` and is at least `u`.
fn root_of(expr: &[String], r: usize, target: i128, found: &mut [Option<(i128, String)>]) -> Root {
    if target < 0 {
        return Root::Unknown;
    }
    let at = |u: i128, found: &mut [Option<(i128, String)>]| {
        found[r] = Some((u, String::new()));
        let v = eval(expr, found);
        found[r] = None;
        v
    };
    let (mut lo, mut hi) = (0i128, target);
    while lo <= hi {
        let mid = lo + (hi - lo) / 2;
        match at(mid, found) {
            Eval::Value(x) if x == target => return Root::Found(mid),
            Eval::Value(x) if x < target => lo = mid + 1,
            Eval::Value(_) | Eval::Overflow => hi = mid - 1,
            Eval::Unbound | Eval::DivZero => return Root::Unknown,
        }
    }
    Root::None
}

enum Eval {
    Value(i128),
    Unbound,
    DivZero,
    Overflow,
}

fn eval(expr: &[String], found: &[Option<(i128, String)>]) -> Eval {
    let mut stack: Vec<i128> = Vec::new();
    for t in expr {
        if let Some(k) = t.strip_prefix('v').and_then(|k| k.parse::<usize>().ok()) {
            match found.get(k) {
                Some(Some((v, _))) => stack.push(*v),
                _ => return Eval::Unbound,
            }
        } else if let Ok(n) = t.parse::<i128>() {
            stack.push(n);
        } else {
            let (Some(b), Some(a)) = (stack.pop(), stack.pop()) else {
                return Eval::Overflow;
            };
            let r = match t.as_str() {
                "+" => a.checked_add(b),
                "-" => a.checked_sub(b),
                "*" => a.checked_mul(b),
                // Division truncates toward zero, as KIND-3 says.
                "/" if b == 0 => return Eval::DivZero,
                "/" => a.checked_div(b),
                _ => None,
            };
            match r {
                Some(x) => stack.push(x),
                None => return Eval::Overflow,
            }
        }
    }
    match stack.as_slice() {
        [x] => Eval::Value(*x),
        _ => Eval::Overflow,
    }
}

/// Where a value was found, as an error says it, or nothing where no error
/// will.
enum At {
    Said(String),
    Unsaid,
}

impl At {
    fn then(&self, more: impl Fn(&str) -> String) -> At {
        match self {
            At::Said(s) => At::Said(more(s)),
            At::Unsaid => At::Unsaid,
        }
    }

    fn text(&self) -> String {
        match self {
            At::Said(s) => s.clone(),
            At::Unsaid => String::new(),
        }
    }
}

/// The length, row count or integer that the value at `ptr` is read for.
unsafe fn leaf(ptr: *const u8, s: &Schema, value: bool, resolve: Resolve) -> Result<i128, DimsError> {
    if value {
        return int_value(ptr, s, resolve);
    }
    if s.serial_type == SerialType::Table {
        if std::ptr::read_unaligned(ptr as *const u32) != TABLE_MAGIC {
            return Err(DimsError::Internal("internal error: a table argument is not an Arrow block".into()));
        }
        return Ok(std::ptr::read_unaligned(ptr.add(TABLE_ROWS_AT) as *const u64) as i128);
    }
    if s.serial_type != SerialType::Array {
        return Err(mismatch());
    }
    Ok(std::ptr::read_unaligned(ptr as *const Array).size as i128)
}

fn mismatch() -> DimsError {
    DimsError::Internal("internal error: a dims path does not match its argument's schema".into())
}

type Visit<'a> = &'a mut dyn FnMut(*const u8, &Schema, &At) -> Result<(), DimsError>;

/// Call `f` on each value at `path` from the value at `ptr`, with the
/// indices that reach it.
unsafe fn visit(ptr: *const u8, s: &Schema, path: &[Step], at: At, resolve: Resolve, f: Visit) -> Result<(), DimsError> {
    match path.split_first() {
        None => f(ptr, s, &at)?,
        Some((Step::Each, rest)) => {
            if s.serial_type != SerialType::Array || s.parameters.is_empty() {
                return Err(mismatch());
            }
            let a = std::ptr::read_unaligned(ptr as *const Array);
            if a.size == 0 {
                return Ok(());
            }
            let base = resolve(a.data).map_err(DimsError::Internal)?;
            let e = &s.parameters[0];
            for i in 0..a.size {
                visit(base.add(i * e.width), e, rest, at.then(|x| format!("{}[{}]", x, i)), resolve, f)?;
            }
        }
        Some((Step::Field(k), rest)) => {
            if !matches!(s.serial_type, SerialType::Tuple | SerialType::Map) {
                return Err(mismatch());
            }
            let (Some(off), Some(field)) = (s.offsets.get(*k), s.parameters.get(*k)) else {
                return Err(mismatch());
            };
            let at = at.then(|x| match s.keys.get(*k) {
                Some(key) => format!("{}.{}", x, key),
                None => format!("{}.{}", x, k),
            });
            visit(ptr.add(*off), field, rest, at, resolve, f)?;
        }
        Some((Step::Some, rest)) => {
            if s.serial_type != SerialType::Optional || s.parameters.is_empty() {
                return Err(mismatch());
            }
            let rel = std::ptr::read_unaligned(ptr as *const RelPtr);
            if rel != RELNULL {
                visit(resolve(rel).map_err(DimsError::Internal)?, &s.parameters[0], rest, at, resolve, f)?;
            }
        }
        Some((Step::Arm(k), rest)) => {
            let (SerialType::Variant, Some(arm), Some(key)) = (s.serial_type, s.parameters.get(*k), s.keys.get(*k)) else {
                return Err(mismatch());
            };
            if std::ptr::read(ptr) as usize == *k {
                let fields = resolve(crate::slots::variant_payload(ptr)).map_err(DimsError::Internal)?;
                visit(fields, arm, rest, at.then(|x| format!("{}.{}", x, key)), resolve, f)?;
            }
        }
    }
    Ok(())
}

unsafe fn int_value(ptr: *const u8, s: &Schema, resolve: Resolve) -> Result<i128, DimsError> {
    let r = |n: usize| -> i128 {
        match n {
            1 => std::ptr::read_unaligned(ptr as *const i8) as i128,
            2 => std::ptr::read_unaligned(ptr as *const i16) as i128,
            4 => std::ptr::read_unaligned(ptr as *const i32) as i128,
            _ => std::ptr::read_unaligned(ptr as *const i64) as i128,
        }
    };
    Ok(match s.serial_type {
        SerialType::Sint8 => r(1),
        SerialType::Sint16 => r(2),
        SerialType::Sint32 => r(4),
        SerialType::Sint64 => r(8),
        SerialType::Uint8 => std::ptr::read_unaligned(ptr) as i128,
        SerialType::Uint16 => std::ptr::read_unaligned(ptr as *const u16) as i128,
        SerialType::Uint32 => std::ptr::read_unaligned(ptr as *const u32) as i128,
        SerialType::Uint64 => std::ptr::read_unaligned(ptr as *const u64) as i128,
        SerialType::Int => {
            let size = std::ptr::read_unaligned(ptr as *const usize);
            let word = ptr.add(crate::slots::INT_WORD_OFFSET);
            match size {
                0 => 0,
                1 => std::ptr::read_unaligned(word as *const i64) as i128,
                2 => {
                    let limbs = resolve(std::ptr::read_unaligned(word as *const RelPtr)).map_err(DimsError::Internal)? as *const u64;
                    let lo = std::ptr::read_unaligned(limbs) as u128;
                    let hi = std::ptr::read_unaligned(limbs.add(1)) as u128;
                    ((hi << 64) | lo) as i128
                }
                _ => return Err(DimsError::Input("a label's value is too large to check its dimensions".into())),
            }
        }
        SerialType::Nil
        | SerialType::Bool
        | SerialType::Float32
        | SerialType::Float64
        | SerialType::String
        | SerialType::Array
        | SerialType::Tuple
        | SerialType::Map
        | SerialType::Optional
        | SerialType::Table
        | SerialType::Recur
        | SerialType::IFile
        | SerialType::OStream
        | SerialType::IStream
        | SerialType::Alphabet
        | SerialType::Variant
        | SerialType::Enum => {
            return Err(DimsError::Internal("internal error: a label in a dims constraint is not an integer".into()))
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::schema::parse_schema;

    fn dims(v: &str) -> Dims {
        Dims::parse(&serde_json::from_str(v).unwrap(), "f").unwrap()
    }

    fn label(i: usize, _: Option<&str>) -> (String, String) {
        (format!("#{}", i), String::new())
    }

    // An array header whose data pointer is the address itself, so that
    // `resolve` is the identity.
    fn array(elems: &[i64]) -> (Array, Vec<i64>) {
        let data = elems.to_vec();
        (Array { size: data.len(), data: data.as_ptr() as RelPtr }, data)
    }

    fn run(d: &Dims, args: &[(*const u8, &Schema)]) -> Result<(), String> {
        let vals: Vec<Option<(*const u8, &Schema)>> = args.iter().map(|a| Some(*a)).collect();
        let resolve = |r: RelPtr| Ok(r as *const u8);
        unsafe { d.check(&vals, &label, &resolve) }.map_err(|e| e.to_string())
    }

    #[test]
    fn a_shared_length_must_agree() {
        let d = dims(r#"{"vars":["n"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"},{"var":0,"arg":1,"path":[],"of":"length"}],"conds":[]}"#);
        let s = parse_schema("ai8").unwrap();
        let (a, _ka) = array(&[1, 2]);
        let (b, _kb) = array(&[3, 4]);
        let (c, _kc) = array(&[5]);
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(p(&a), &s), (p(&b), &s)]).is_ok());
        let e = run(&d, &[(p(&a), &s), (p(&c), &s)]).unwrap_err();
        assert!(e.contains("n is 2 from the length of #0, but the length of #1 is 1"), "{e}");
    }

    #[test]
    fn a_negative_dividend_is_refused_by_its_condition() {
        // (w - 7) / 2 is written with the condition w - 7 >= 0 before it:
        // -1 / 2 is 0 toward zero, which its own condition allows.
        let d = dims(r#"{"vars":["w"],"bind":[{"var":0,"arg":0,"path":[],"of":"value"}],"conds":[{"expr":["v0","7","-"],"text":"d"},{"expr":["v0","7","-","2","/"],"text":"q"}]}"#);
        let s = parse_schema("i8").unwrap();
        let w: i64 = 7;
        assert!(run(&d, &[(&w as *const i64 as *const u8, &s)]).is_ok());
        let w: i64 = 6;
        assert!(run(&d, &[(&w as *const i64 as *const u8, &s)]).unwrap_err().contains("d >= 0 does not hold"));
    }

    /// Conditions over `vars`, the last `open` of which have no value.
    fn fit_of(vars: &[i128], open: usize, conds: &[Cond]) -> Fit {
        let mut found: Vec<Option<(i128, String)>> = vars.iter().map(|v| Some((*v, String::new()))).collect();
        found.extend(vec![None; open]);
        fits(&conds.iter().collect::<Vec<_>>(), &found)
    }

    fn cond(expr: &str, len: Option<usize>, multiple: Option<i128>) -> Cond {
        Cond { expr: expr.split_whitespace().map(str::to_string).collect(), text: expr.into(), len, multiple, root: None }
    }

    #[test]
    fn a_length_under_an_empty_list_must_fit() {
        // f :: k@Int -> [Vector n Int] -> Vector (k - n) Int
        let d = dims(r#"{"vars":["k","n"],"bind":[{"var":0,"arg":0,"path":[],"of":"value"},{"var":1,"arg":1,"path":["*"],"of":"length"}],"conds":[{"expr":["v0","v1","-"],"text":"k - n"}]}"#);
        let (int, list) = (parse_schema("i8").unwrap(), parse_schema("aai8").unwrap());
        let (empty, _keep) = array(&[]);
        let run_at = |k: i64| run(&d, &[(&k as *const i64 as *const u8, &int), (&empty as *const Array as *const u8, &list)]);
        assert!(run_at(0).is_ok());
        let e = run_at(-1).unwrap_err();
        assert!(e.contains("the input gives no value of n, and none meets k - n >= 0, with k = -1"), "{e}");
    }

    #[test]
    fn missing_lengths_meet_their_conditions_together() {
        // n >= 3 and n <= k hold apart at k = 2, but not together.
        let both = [cond("v1 3 -", None, None), cond("v0 v1 -", None, None)];
        assert!(matches!(fit_of(&[2], 1, &both), Fit::No));
        assert!(matches!(fit_of(&[3], 1, &both), Fit::Yes));
        // 2 * n = k has a natural n when k is even.
        assert!(matches!(fit_of(&[5], 1, &[cond("2 v1 *", Some(0), None)]), Fit::No));
        assert!(matches!(fit_of(&[6], 1, &[cond("2 v1 *", Some(0), None)]), Fit::Yes));
        assert!(matches!(fit_of(&[], 2, &[cond("v0 v1 *", None, None)]), Fit::Unclear));
    }

    fn answer(known: &[i128], missing: usize, conds: Vec<Cond>) -> Result<(), String> {
        let vars = (0..known.len() + missing).map(|i| format!("x{i}")).collect();
        let d = Dims { name: "f".into(), vars, bind: Vec::new(), conds, each: Vec::new() };
        let mut found: Vec<_> = known.iter().map(|v| Some((*v, String::new()))).collect();
        found.resize(known.len() + missing, None);
        d.fit(&mut found).map_err(|e| e.to_string())
    }

    #[test]
    fn only_the_constructor_a_value_holds_is_read() {
        let d = dims(
            r#"{"vars":["n","m"],"bind":[
              {"var":0,"arg":0,"path":["a1","f0"],"of":"length"},
              {"var":0,"arg":0,"path":["a2","f0"],"of":"length"},
              {"var":1,"arg":0,"path":["a2","f1"],"of":"length"},
              {"var":0,"arg":1,"path":[],"of":"length"}],"conds":[{"expr":["v0","v1","-"],"text":"n - m"}],"name":"f"}"#,
        );
        let s = parse_schema("v34None04Lone1aj4Both2ajaj").unwrap();
        let v = parse_schema("aj").unwrap();
        let (two, _t) = array(&[1, 2]);
        let (three, _h) = array(&[1, 2, 3]);
        let run = |tag: u8, fields: &[Array], other: &Array| {
            let payload = if fields.is_empty() { RELNULL as i64 } else { fields.as_ptr() as i64 };
            let slot = [tag as i64, payload];
            let args = [Some((slot.as_ptr() as *const u8, &s)), Some((other as *const Array as *const u8, &v))];
            unsafe { d.check(&args, &label, &|r| Ok(r as usize as *const u8)) }.map_err(|e| e.to_string())
        };
        let copy = |a: &Array| unsafe { std::ptr::read(a) };
        assert_eq!(run(0, &[], &two), Ok(()));
        assert_eq!(run(1, &[copy(&two)], &two), Ok(()));
        let e = run(1, &[copy(&three)], &two).unwrap_err();
        assert!(e.contains("n is 3 from the length of #0.Lone.0, but the length of #1 is 2"), "{e}");
        assert_eq!(run(2, &[copy(&three), copy(&two)], &three), Ok(()));
        assert!(run(2, &[copy(&two), copy(&three)], &two).is_err());
    }

    #[test]
    fn a_length_is_searched_for_only_where_the_expression_grows() {
        // n * n * k + n = 0 and n - 1 >= 0, at k = -1.
        let conds = || vec![cond("v2 v2 * v0 * v2 +", Some(1), None), cond("v2 1 -", None, None)];
        let e = answer(&[-1, 0], 1, conds()).unwrap_err();
        assert!(e.contains("cannot tell"), "{e}");
        assert!(answer(&[0, 3], 1, conds()).is_ok());
        assert!(answer(&[1, 6], 1, conds()).is_ok());
        assert!(answer(&[1, 5], 1, conds()).is_err());
    }

    #[test]
    fn an_equation_is_free_once_another_gives_its_length() {
        // n * n = 0, and n + a * b + m = 0.
        let conds = vec![cond("v2 v2 *", Some(0), None), cond("v2 v3 v4 * + v5 +", Some(1), None)];
        assert_eq!(answer(&[0, 0], 4, conds), Ok(()));
    }

    #[test]
    fn missing_lengths_are_removed_in_any_order_that_works() {
        let conds = vec![
            cond("2 v0 * v1 - v2 -", None, None),
            cond("2 v0 * v1 + v2 +", None, None),
            cond("0 v0 - v1 - v2 -", None, None),
            cond("0 v0 - v1 + v2 +", None, None),
        ];
        assert_eq!(answer(&[], 3, conds), Ok(()));
    }

    /// The relation sets the compiler accepts (Y) are decided for every
    /// input. The compiler's unit tests read the same file.
    #[test]
    fn what_the_compiler_accepts_is_decided() {
        let read = |c: &str| match c.split('|').collect::<Vec<_>>()[..] {
            ["n", _, e] => cond(e, None, None),
            ["e", l, e] => cond(e, l.parse().ok(), None),
            ["m", l, m] => cond("", l.parse().ok(), m.parse().ok()),
            _ => panic!("{c}"),
        };
        let mut unclear = 0;
        for line in include_str!("../tests/missing-lengths.txt").lines() {
            for i in 0..96 {
                let known = [i % 6 - 2, [0, 1, 2, 5][i as usize / 6 % 4], [0, 1, 3, 4][i as usize / 24]];
                let conds = line[2..].split_terminator(';').map(read).collect();
                if answer(&known, 3, conds).is_err_and(|e| e.contains("cannot tell")) {
                    assert!(line.starts_with('N'), "{known:?} {line}");
                    unclear += 1;
                }
            }
        }
        assert!(unclear > 0);
    }

    /// Every answer over small random conditions is the one a search gives.
    #[test]
    fn missing_lengths_agree_with_a_search() {
        let mut state = 0x9E37_79B9_7F4A_7C15u64;
        let mut pick = |n: u64| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state % n
        };
        fn expr(depth: u32, pick: &mut dyn FnMut(u64) -> u64) -> String {
            if depth == 0 || pick(4) == 0 {
                return if pick(3) == 0 { pick(5).to_string() } else { format!("v{}", pick(4)) };
            }
            match pick(7) {
                0 => format!("{} {} *", pick(3), expr(depth - 1, pick)),
                6 => format!("{} {} *", expr(depth - 1, pick), expr(depth - 1, pick)),
                1 => format!("{} {} /", expr(depth - 1, pick), 1 + pick(3)),
                2 | 3 => format!("{} {} +", expr(depth - 1, pick), expr(depth - 1, pick)),
                _ => format!("{} {} -", expr(depth - 1, pick), expr(depth - 1, pick)),
            }
        }
        let mut seen = [0; 3];
        for _ in 0..3000 {
            let known = [pick(9) as i128 - 3, pick(9) as i128];
            let conds: Vec<Cond> = (0..1 + pick(3))
                .map(|_| {
                    let e = expr(2, &mut pick);
                    match pick(4) {
                        0 => cond(&e, Some(pick(4) as usize), None),
                        1 => cond("", Some(1 + pick(3) as usize), Some(1 + pick(3) as i128)),
                        _ => cond(&e, None, None),
                    }
                })
                .collect();
            let met = |conds: &[Cond], n: i128, m: i128| {
                let found: Vec<_> = [known[0], known[1], n, m].iter().map(|v| Some((*v, String::new()))).collect();
                conds.iter().filter(|c| c.names(2) || c.names(3)).all(|c| {
                    let len = c.len.map(|l| [known[0], known[1], n, m][l]);
                    if let (Some(l), Some(k)) = (len, c.multiple) {
                        return l >= 0 && l % k == 0;
                    }
                    defined(&c.expr, &found) && matches!(eval(&c.expr, &found), Eval::Value(x) if len.map_or(x >= 0, |l| l == x))
                })
            };
            let within = |conds: &[Cond], top: i128| (0..top).any(|n| (0..top).any(|m| met(conds, n, m)));
            let some = within(&conds, 40);
            let show = format!("{:?} {:?}", known, conds.iter().map(|c| (&c.text, c.len, c.multiple)).collect::<Vec<_>>());
            let d = Dims { name: "f".into(), vars: ["k", "l", "n", "m"].map(String::from).into(), bind: Vec::new(), conds, each: Vec::new() };
            let mut found: Vec<_> = known.iter().map(|v| Some((*v, String::new()))).chain([None, None]).collect();
            match d.fit(&mut found) {
                Ok(()) => {
                    seen[0] += 1;
                    assert!(some || within(&d.conds, 400), "{show}");
                }
                Err(e) if e.to_string().contains("cannot tell") => seen[2] += 1,
                Err(e) => {
                    seen[1] += 1;
                    assert!(!some, "{show} {e}");
                }
            }
        }
        assert!(seen[0] > 250 && seen[1] > 250 && seen[2] < 900, "{seen:?}");
    }

    /// Whether every dividend is a natural and every divisor positive.
    fn defined(expr: &[String], found: &[Option<(i128, String)>]) -> bool {
        (0..expr.len()).filter(|&i| expr[i] == "/").all(|i| {
            let (mut need, mut from) = (1, i - 1);
            while need > 0 {
                need += if matches!(expr[from - 1].as_str(), "+" | "-" | "*" | "/") { 1 } else { -1 };
                from -= 1;
            }
            matches!(eval(&expr[from..i - 1], found), Eval::Value(x) if x >= 0)
        })
    }

    #[test]
    fn a_zero_divisor_and_overflow_fail() {
        let found = vec![Some((0i128, String::new()))];
        assert!(matches!(eval(&["1".into(), "v0".into(), "/".into()], &found), Eval::DivZero));
        let big = vec![Some((i128::MAX, String::new()))];
        assert!(matches!(eval(&["v0".into(), "1".into(), "+".into()], &big), Eval::Overflow));
        assert!(matches!(eval(&["v1".into()], &found), Eval::Unbound));
    }

    #[test]
    fn a_length_expression_must_equal_its_value() {
        // f :: Vector n Int -> Vector (n + 1) Int
        let d = dims(r##"{"vars":["n","#n + 1"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"},{"var":1,"arg":1,"path":[],"of":"length"}],"conds":[{"len":1,"expr":["v0","1","+"],"text":"n + 1"}]}"##);
        let s = parse_schema("ai8").unwrap();
        let (a, _ka) = array(&[1, 2]);
        let (b, _kb) = array(&[1, 2, 3]);
        let (c, _kc) = array(&[1]);
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(p(&a), &s), (p(&b), &s)]).is_ok());
        let e = run(&d, &[(p(&a), &s), (p(&c), &s)]).unwrap_err();
        assert!(e.contains("the length of #1 is 1, but its type requires n + 1 = 3, with n = 2"), "{e}");
    }

    #[test]
    fn every_element_of_a_list_is_read() {
        let d = dims(r#"{"vars":["n"],"bind":[{"var":0,"arg":0,"path":["*"],"of":"length"}],"conds":[]}"#);
        let s = parse_schema("aai8").unwrap();
        let (x, _kx) = array(&[1, 2]);
        let (y, _ky) = array(&[3]);
        let rows = [x, y];
        let outer = Array { size: 2, data: rows.as_ptr() as RelPtr };
        let e = run(&d, &[(&outer as *const Array as *const u8, &s)]).unwrap_err();
        assert!(e.contains("the length of #0[1] is 1"), "{e}");
        let empty = Array { size: 0, data: RELNULL };
        assert!(run(&d, &[(&empty as *const Array as *const u8, &s)]).is_ok());
    }

    #[test]
    fn each_value_meets_its_own_contract() {
        // f :: [(Vector n I8, Vector n I8)] -> Int, with an n for each pair
        let shared = r#""vars":["n"],"bind":[{"var":0,"arg":0,"path":["f0"],"of":"length"},{"var":0,"arg":0,"path":["f1"],"of":"length"}]"#;
        let own = |conds: &str| {
            dims(&format!(r#"{{"vars":[],"bind":[],"conds":[],"each":[{{"arg":0,"path":["*"],{shared},"conds":{conds}}}]}}"#))
        };
        let s = parse_schema("at2ai8ai8").unwrap();
        let (one, _k1) = array(&[1]);
        let (two, _k2) = array(&[1, 2]);
        let check = |d: &Dims, rows: &[[&Array; 2]]| {
            let flat: Vec<[Array; 2]> =
                rows.iter().map(|r| r.map(|a| Array { size: a.size, data: a.data })).collect();
            let outer = Array { size: flat.len(), data: flat.as_ptr() as RelPtr };
            run(d, &[(&outer as *const Array as *const u8, &s)])
        };
        let d = own("[]");
        assert_eq!(d.args().collect::<Vec<_>>(), [0]);
        assert!(check(&d, &[[&one, &one], [&two, &two]]).is_ok());
        let e = check(&d, &[[&one, &one], [&two, &one]]).unwrap_err();
        assert!(e.contains("n is 2 from the length of #0[1].0, but the length of #0[1].1 is 1"), "{e}");
        let d = own(r#"[{"expr":["v0","2","-"],"text":"n - 2"}]"#);
        assert!(check(&d, &[[&two, &two]]).is_ok());
        let e = check(&d, &[[&two, &two], [&one, &one]]).unwrap_err();
        assert!(e.contains("n = 1 (the length of #0[1].0)"), "{e}");
    }

    #[test]
    fn a_header_value_binds_its_dimension() {
        // f :: M m k Real -> M k n Real -> Int, with M's header ((m@Int, n@Int), ...)
        #[repr(C)]
        struct Hdr {
            m: i64,
            n: i64,
            xs: Array,
        }
        let d = dims(r##"{"vars":["m","k","#m * k"],"bind":[
            {"var":0,"arg":0,"path":["f0","f0"],"of":"value","header":{"desc":"m in the M header","depth":2}},
            {"var":1,"arg":0,"path":["f0","f1"],"of":"value","header":{"desc":"n in the M header","depth":2}},
            {"var":2,"arg":0,"path":["f1"],"of":"length"},
            {"var":1,"arg":1,"path":["f0","f0"],"of":"value","header":{"desc":"m in the M header","depth":2}}],
            "conds":[{"expr":["v0"],"text":"m"},{"len":2,"expr":["v0","v1","*"],"text":"m * k"}]}"##);
        let s = parse_schema("t2t2i8i8ai8").unwrap();
        let (xs, _k) = array(&[1, 2, 3, 4, 5, 6]);
        let a = Hdr { m: 2, n: 3, xs };
        let (ys, _k2) = array(&[1, 2, 3]);
        let b = Hdr { m: 3, n: 1, xs: ys };
        let c = Hdr { m: 2, n: 1, xs: Array { size: 2, data: b.xs.data } };
        let p = |x: &Hdr| x as *const Hdr as *const u8;
        assert!(run(&d, &[(p(&a), &s), (p(&b), &s)]).is_ok());
        let e = run(&d, &[(p(&a), &s), (p(&c), &s)]).unwrap_err();
        assert!(e.contains("k is 3 from the value of n in the M header of #0, but the value of m in the M header of #1 is 2"), "{e}");
        let short = Hdr { m: 2, n: 3, xs: Array { size: 5, data: a.xs.data } };
        let e = run(&d, &[(p(&short), &s), (p(&b), &s)]).unwrap_err();
        assert!(e.contains("the length of #0.1 is 5, but its type requires m * k = 6"), "{e}");
        let neg = Hdr { m: -1, n: 3, xs: Array { size: 0, data: RELNULL } };
        let e = run(&d, &[(p(&neg), &s), (p(&b), &s)]).unwrap_err();
        assert!(e.contains("m >= 0 does not hold, with m = -1"), "{e}");
    }

    #[test]
    fn a_literal_dimension_names_only_itself() {
        let d = dims(r##"{"vars":["#2"],"bind":[{"var":0,"arg":0,"path":[],"of":"value"}],"conds":[{"len":0,"expr":["2"],"text":"2"}]}"##);
        let s = parse_schema("i8").unwrap();
        let w: i64 = 3;
        let e = run(&d, &[(&w as *const i64 as *const u8, &s)]).unwrap_err();
        assert!(e.ends_with("the value of #0 is 3, but its type requires 2"), "{e}");
    }

    #[test]
    fn a_table_binds_its_row_count() {
        let d = dims(r#"{"vars":["n"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"},{"var":0,"arg":1,"path":[],"of":"length"}],"conds":[]}"#);
        let t = parse_schema("T").unwrap();
        let s = parse_schema("ai8").unwrap();
        let mut block = [0u8; 64];
        block[..4].copy_from_slice(&TABLE_MAGIC.to_ne_bytes());
        block[TABLE_ROWS_AT..TABLE_ROWS_AT + 8].copy_from_slice(&2u64.to_ne_bytes());
        let (a, _ka) = array(&[1, 2]);
        let (b, _kb) = array(&[1]);
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(block.as_ptr(), &t), (p(&a), &s)]).is_ok());
        let e = run(&d, &[(block.as_ptr(), &t), (p(&b), &s)]).unwrap_err();
        assert!(e.contains("n is 2 from the row count of #0, but the length of #1 is 1"), "{e}");
    }

    #[test]
    fn a_length_must_be_a_multiple() {
        // f :: Vector (2 * n) Int -> Int
        let d = dims(r##"{"vars":["#2 * n"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"}],"conds":[{"len":0,"multiple":2,"expr":[],"text":"2 * n"}]}"##);
        let s = parse_schema("ai8").unwrap();
        let (a, _ka) = array(&[1, 2]);
        let (b, _kb) = array(&[1, 2, 3]);
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(p(&a), &s)]).is_ok());
        let e = run(&d, &[(p(&b), &s)]).unwrap_err();
        assert!(e.ends_with("the length of #0 is 3, but its type requires 2 * n, a multiple of 2"), "{e}");
    }

    #[test]
    fn a_length_finds_the_variable_it_needs() {
        // f :: Vector (n * n) Int -> Int
        let d = dims(r##"{"vars":["#n * n","n"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"}],"conds":[{"len":0,"root":1,"expr":["v1","v1","*"],"text":"n * n"}]}"##);
        let s = parse_schema("ai8").unwrap();
        let (a, _ka) = array(&[1, 2, 3, 4]);
        let (b, _kb) = array(&[1, 2, 3]);
        let (c, _kc) = array(&[]);
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(p(&a), &s)]).is_ok());
        assert!(run(&d, &[(p(&c), &s)]).is_ok());
        let e = run(&d, &[(p(&b), &s)]).unwrap_err();
        assert!(e.ends_with("the length of #0 is 3, but its type requires n * n for some n, and no n gives 3"), "{e}");
    }

    #[test]
    fn a_search_waits_for_its_other_variables() {
        // f :: Vector (n * n + m) Int -> [Vector m Int] -> Int, the list empty
        let d = dims(r##"{"vars":["#n * n + m","m","n"],"bind":[{"var":0,"arg":0,"path":[],"of":"length"},{"var":1,"arg":1,"path":["*"],"of":"length"}],"conds":[{"len":0,"root":2,"expr":["v2","v2","*","v1","+"],"text":"n * n + m"}]}"##);
        let s = parse_schema("ai8").unwrap();
        let ls = parse_schema("aai8").unwrap();
        let (a, _ka) = array(&[1, 2, 3]);
        let empty = Array { size: 0, data: RELNULL };
        let p = |x: &Array| x as *const Array as *const u8;
        assert!(run(&d, &[(p(&a), &s), (p(&empty), &ls)]).is_ok());
    }
}
