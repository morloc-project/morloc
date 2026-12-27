use crate::mlc::types::_builtin::Try;
use std::sync::atomic::{AtomicUsize, Ordering};

static MADE: AtomicUsize = AtomicUsize::new(0);

pub fn parse_int(s: &str) -> Result<i64, String> { s.parse().map_err(|_| format!("bad {s}")) }
pub fn parse_size(s: &str) -> Result<usize, String> { s.parse().map_err(|_| format!("bad {s}")) }
pub fn split(s: &str) -> Result<Vec<String>, String> {
    if s == "no" { Err("none".to_string()) } else { Ok(s.chars().map(String::from).collect()) }
}
pub fn own_try(s: &str) -> Try<String, i64> {
    match s.parse::<i64>() {
        Ok(n) => Try::Ok((n,).into()),
        Err(_) => Try::Err((s.to_string(),).into()),
    }
}
pub fn mk(n: i64) -> Result<Vec<i64>, String> {
    let xs: Vec<i64> = (0..n).collect();
    MADE.store(xs.as_ptr() as usize, Ordering::SeqCst);
    Ok(xs)
}
pub fn is_made(xs: &[i64]) -> i64 { (xs.as_ptr() as usize == MADE.load(Ordering::SeqCst)) as i64 }
pub fn check_it(n: i64) -> Result<(), String> { if n > 0 { Ok(()) } else { Err("not positive".to_string()) } }
pub fn read_it(p: &std::path::Path) -> Result<String, String> {
    std::fs::read_to_string(p).map_err(|_| format!("cannot read {}", p.display()))
}
