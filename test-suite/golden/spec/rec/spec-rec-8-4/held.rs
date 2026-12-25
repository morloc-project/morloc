use std::sync::atomic::{AtomicI64, Ordering};

static CLONES: AtomicI64 = AtomicI64::new(0);

pub struct Counted { pub v: i64 }

impl Clone for Counted {
    fn clone(&self) -> Counted {
        CLONES.fetch_add(1, Ordering::SeqCst);
        Counted { v: self.v }
    }
}

#[derive(Clone)]
pub struct Holder { pub c: std::sync::Arc<Counted>, pub n: i64 }

#[derive(Clone)]
pub struct Outer { pub h: std::sync::Arc<Holder>, pub k: i64 }

pub struct Once { pub v: i64 }
pub struct Single { pub boxed: Box<Once>, pub plain: Once }

pub fn pack_counted(x: i64) -> Counted { Counted { v: x } }
pub fn unpack_counted(c: &Counted) -> i64 { c.v }
pub fn make(x: i64) -> Counted { Counted { v: x } }
pub fn mk_holder(x: i64) -> Holder { Holder { c: Counted { v: x }.into(), n: x } }
pub fn mk_outer(x: i64) -> Outer { Outer { h: mk_holder(x).into(), k: x } }
pub fn mk_single(x: i64) -> Single { Single { boxed: Box::new(Once { v: x }), plain: Once { v: x + 1 } } }
pub fn eat(mut c: Counted) -> Counted { c.v += 1; c }
pub fn tally(c: &Counted) -> Vec<i64> { vec![c.v, CLONES.load(Ordering::SeqCst)] }
pub fn look(h: &Holder) -> Vec<i64> { vec![h.c.v, h.n, CLONES.load(Ordering::SeqCst)] }
pub fn look_both(a: &Holder, b: &Holder) -> Vec<i64> {
    vec![a.c.v, a.n, b.c.v, b.n, CLONES.load(Ordering::SeqCst)]
}
pub fn spend(o: Once) -> i64 { o.v }
pub fn tally_both(a: &Counted, b: &Counted) -> Vec<i64> { vec![a.v, b.v, CLONES.load(Ordering::SeqCst)] }

#[derive(Clone)]
pub struct Perhaps { pub o: Option<Counted>, pub n: i64 }
pub struct Case { pub single: Box<Single>, pub k: i64 }
#[derive(Clone)]
pub struct Tree { pub label: std::sync::Arc<String>, pub kids: Vec<Tree> }

pub fn mk_perhaps(x: i64) -> Perhaps { Perhaps { o: Some(Counted { v: x }), n: x } }
pub fn look_opt(o: &Option<Counted>) -> Vec<i64> {
    vec![o.as_ref().map_or(0, |c| c.v), CLONES.load(Ordering::SeqCst)]
}
pub fn look_outer(a: &Outer, b: &Outer) -> Vec<i64> {
    vec![a.h.c.v, a.h.n, b.h.c.v, b.h.n, CLONES.load(Ordering::SeqCst)]
}
pub fn mk_case(x: i64) -> Case { Case { single: mk_single(x).into(), k: x } }
pub fn spend_case(c: Case) -> Vec<i64> { vec![c.single.boxed.v, c.single.plain.v, c.k] }
pub fn mk_tree(x: i64) -> Tree {
    let leaf = |v: i64| Tree { label: "x".repeat(v as usize).into(), kids: Vec::new() };
    Tree { label: String::new().into(), kids: vec![leaf(x + 1), leaf(x + 2)] }
}
pub fn len_str(s: &str) -> i64 { s.len() as i64 }
