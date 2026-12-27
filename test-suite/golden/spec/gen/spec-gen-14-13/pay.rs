#[derive(Clone)]
pub struct Pay { key: i64 }
pub fn pay_pack(k: i64) -> Pay { Pay { key: k } }
pub fn pay_unpack(p: &Pay) -> i64 { p.key }
pub fn mkp(k: i64) -> Pay { pay_pack(k) }
pub fn keyp(p: &Pay) -> i64 { p.key }
