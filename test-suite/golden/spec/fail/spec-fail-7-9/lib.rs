#[derive(Clone)]
pub struct P { pub n: i64 }
pub fn p_pack(n: i64) -> P { P { n } }
pub fn p_unpack(p: &P) -> i64 { if p.n < 1 { panic!("rust cannot send") } p.n }
pub fn mk(n: i64) -> P { P { n } }
pub fn val(p: &P) -> i64 { p.n }
pub fn add(a: i64, b: i64) -> i64 { a + b }
