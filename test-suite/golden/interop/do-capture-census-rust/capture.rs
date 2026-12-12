use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::Mutex;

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

pub fn apply_r<F: Fn(&i64) -> i64>(f: F, x: i64) -> i64 { f(&x) }

// keep stores a thunk past the call that gives it; run_kept runs it later.
static KEPT: Mutex<Option<Box<dyn Fn() -> i64 + Send>>> = Mutex::new(None);

pub fn keep<F: Fn() -> i64 + Send + 'static>(t: F) -> i64 {
    *KEPT.lock().unwrap() = Some(Box::new(t));
    0
}

pub fn run_kept(x: i64) -> i64 {
    let k = KEPT.lock().unwrap();
    (k.as_ref().unwrap())() + x
}

// The value it is given, then the payload copies made so far.
pub fn census(v: i64) -> (i64, i64) { (v, COPIES.load(Ordering::SeqCst)) }
