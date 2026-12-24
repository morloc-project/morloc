#[derive(Clone)]
pub struct P { pub n: i64 }
pub fn p_pack(n: i64) -> P { P { n } }
pub fn p_unpack(p: &P) -> i64 { if p.n < 1 { panic!("cannot send") } p.n }
pub fn mk(n: i64) -> P { P { n } }
pub fn on_thread(f: impl Fn(&i64) -> i64 + Sync, xs: &[i64]) -> Vec<i64> {
    std::thread::scope(|s| {
        let jobs: Vec<_> = xs.iter().map(|x| s.spawn(|| f(x))).collect();
        jobs.into_iter().map(|j| j.join().unwrap_or(-1)).collect()
    })
}
