use std::sync::atomic::{AtomicI64, Ordering};

static COPIES: AtomicI64 = AtomicI64::new(0);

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
    let mut n = 0;
    let mut c = c;
    while let Chain::Link(_, t) = c { n += 1; c = t; }
    n
}

pub fn key_v(c: Chain) -> i64 { key_l(&c) }

#[derive(Clone)]
pub struct Pair {
    pub a: i64,
    pub b: Chain,
}

pub fn mk_pair(n: i64) -> Pair { Pair { a: n, b: mk_l(n) } }

pub fn key_p(p: &Pair) -> i64 { 1000 * p.a + key_l(&p.b) }

pub fn two(t: &(Chain, Chain)) -> i64 { 10 * key_l(&t.0) + key_l(&t.1) }

pub fn three(t: &(Chain, Chain, Chain)) -> i64 { 100 * key_l(&t.0) + 10 * key_l(&t.1) + key_l(&t.2) }

pub fn key_ls(xs: &Vec<Chain>) -> i64 { xs.iter().fold(0, |k, x| 10 * k + key_l(x)) }

pub fn add2(a: &Chain, k: i64) -> i64 { 100 * key_l(a) + k }

pub fn keep_any<T>(t: T) -> i64 { drop(t); 1 }

pub fn apply_f<F: Fn(&i64) -> i64>(f: F, x: i64) -> i64 { f(&x) }

// The value it is given, then the payload copies made so far.
pub fn census(v: i64) -> (i64, i64) { (v, COPIES.load(Ordering::SeqCst)) }
