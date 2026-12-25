use std::path::Path;
use std::sync::atomic::{AtomicI64, Ordering};

static CLONES: AtomicI64 = AtomicI64::new(0);

pub struct Counted { pub v: i64 }
impl Clone for Counted {
    fn clone(&self) -> Counted {
        CLONES.fetch_add(1, Ordering::SeqCst);
        Counted { v: self.v }
    }
}
pub fn pack_counted(x: i64) -> Counted { Counted { v: x } }
pub fn unpack_counted(c: &Counted) -> i64 { c.v }

pub fn opt_len(s: Option<&str>) -> i64 { s.map_or(-1, |s| s.len() as i64) }
pub fn opt_string(s: Option<&String>) -> i64 { s.map_or(-1, |s| s.len() as i64) }
pub fn opt_path(s: Option<&Path>) -> bool { s.is_some_and(|p| p.is_absolute()) }
pub fn opt_own(s: Option<String>) -> i64 { s.map_or(-1, |s| s.len() as i64) }
pub fn has_makefile(p: &Path) -> bool { p.ends_with("Makefile") }
pub fn opt_sum(xs: Option<&[f64]>) -> f64 { xs.map_or(-1.0, |xs| xs.iter().sum()) }
pub fn mk_opt(n: i64) -> Option<Counted> { Some(Counted { v: n }) }
pub fn tally(c: Option<&Counted>) -> Vec<i64> { vec![c.map_or(0, |c| c.v), CLONES.load(Ordering::SeqCst)] }
