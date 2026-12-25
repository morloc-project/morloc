pub fn roll(n: i64) -> i64 { n + 100 }
pub fn boom(n: i64) -> i64 { if n < 1 { panic!("boom") } n }
pub fn add(a: i64, b: i64) -> i64 { a + b }
pub fn total(p: (i64, i64)) -> i64 { p.0 + p.1 }
pub fn sumL(xs: &[i64]) -> i64 { xs.iter().sum() }
#[derive(Clone)]
pub struct P { pub n: i64 }
pub fn p_pack(n: i64) -> P { P { n } }
pub fn p_unpack(p: &P) -> i64 { if p.n < 1 { panic!("cannot send") } p.n }
pub fn mkP(n: i64) -> P { P { n } }
pub fn valP(p: &P) -> i64 { p.n }
