use std::sync::atomic::{AtomicI64, Ordering};

static COPIES: AtomicI64 = AtomicI64::new(0);
static READS: AtomicI64 = AtomicI64::new(0);

// A payload from mk_l starts with a -1 link; a clone counts once per payload.
pub enum Chain {
    End,
    Link(i64, Box<Chain>),
}

impl Clone for Chain {
    fn clone(&self) -> Chain {
        match self {
            Chain::End => Chain::End,
            Chain::Link(v, t) => {
                if *v < 0 {
                    COPIES.fetch_add(1, Ordering::SeqCst);
                }
                Chain::Link(*v, t.clone())
            }
        }
    }
}

pub fn mk_l(n: i64) -> Chain {
    let mut c = Chain::End;
    for i in 1..n { c = Chain::Link(i, Box::new(c)); }
    if n > 0 { c = Chain::Link(-1, Box::new(c)); }
    c
}

pub fn key_l(c: &Chain) -> i64 {
    READS.fetch_add(1, Ordering::SeqCst);
    let mut n = 0;
    let mut c = c;
    while let Chain::Link(_, t) = c { n += 1; c = t; }
    n
}

pub fn key_v(c: Chain) -> i64 { key_l(&c) }

pub fn add3(a: i64, b: i64, c: i64) -> i64 { a + b + c }

pub fn add2(a: i64, b: i64) -> i64 { a + b }

pub fn sum_t(a: i64, t: (Chain, i64), c: i64, d: i64) -> i64 { a + t.1 + c + d }

pub fn app3(f: impl Fn(&i64, &i64, &i64) -> i64, a: i64, b: i64, c: i64) -> i64 { f(&a, &b, &c) }

// The payload reads made before this call, plus x.
pub fn seen(x: i64) -> i64 { READS.load(Ordering::SeqCst) + x }

pub fn seen4(a: i64, b: i64, c: i64, d: i64) -> i64 { 1000 * b + a + c + d }

pub fn plus_key(a: i64, c: Chain) -> i64 { a + key_l(&c) }

// The value it is given, then the payload copies made so far.
pub fn census(v: i64) -> (i64, i64) { (v, COPIES.load(Ordering::SeqCst)) }
