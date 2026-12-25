pub fn ident(x: i64) -> i64 { x }
pub fn total(v: &[f64]) -> f64 { v.iter().sum() }
pub fn raised(mut v: Vec<f64>) -> Vec<f64> { for x in v.iter_mut() { *x += 1.0; } v }

static CLONES: std::sync::atomic::AtomicI64 = std::sync::atomic::AtomicI64::new(0);
pub struct Tally(i64);
impl Clone for Tally {
    fn clone(&self) -> Tally {
        CLONES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        Tally(self.0)
    }
}
pub fn pack_tally(x: i64) -> Tally { Tally(x) }
pub fn unpack_tally(t: &Tally) -> i64 { t.0 }
pub fn clones_seen(_: &Tally) -> i64 { CLONES.load(std::sync::atomic::Ordering::Relaxed) }
pub fn bump(t: Tally) -> Tally { Tally(t.0 + 1) }
