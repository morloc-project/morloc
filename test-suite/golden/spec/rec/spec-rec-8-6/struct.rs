#[derive(Clone)]
pub struct Held { pub x: F, pub n: i64 }
pub fn mk_held(n: i64) -> Held { Held { x: 0.5, n } }
pub fn count(h: &Held) -> i64 { h.n }
