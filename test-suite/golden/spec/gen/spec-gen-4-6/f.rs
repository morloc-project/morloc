use crate::mlc::types::_builtin::Try;
pub fn try_half(n: i64) -> Try<String, i64> {
    if n % 2 == 0 { Try::Ok((n / 2,).into()) } else { Try::Err(("odd".to_string(),).into()) }
}
pub fn half_or(d: i64, n: i64) -> i64 {
    match try_half(n) { Try::Ok(m) => m.0, Try::Err(_) => d }
}
