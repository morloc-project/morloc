#[derive(Clone)]
pub struct P { pub n: i64 }
pub fn p_pack(n: i64) -> P { P { n } }
pub fn p_unpack(p: &P) -> i64 { if p.n < 1 { panic!("cannot send") } p.n }
pub fn big(n: i64) -> P { P { n } }
pub fn attempt(f: impl Fn(&i64) -> i64, x: i64) -> i64 {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(&x))).unwrap_or(-1)
}
