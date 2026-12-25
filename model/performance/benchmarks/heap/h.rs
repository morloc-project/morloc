use std::time::Instant;

fn status_kib(key: &str) -> i64 {
    let s = std::fs::read_to_string("/proc/self/status").unwrap_or_default();
    s.lines()
        .find(|l| l.starts_with(key))
        .and_then(|l| l[key.len()..].trim().trim_end_matches(" kB").trim().parse().ok())
        .unwrap_or(-1)
}

fn minflt() -> i64 {
    let mut u: libc_rusage = unsafe { std::mem::zeroed() };
    unsafe { getrusage(0, &mut u) };
    u.ru_minflt
}

#[repr(C)]
struct libc_rusage {
    ru_utime: [i64; 2],
    ru_stime: [i64; 2],
    ru_maxrss: i64,
    ru_ixrss: i64,
    ru_idrss: i64,
    ru_isrss: i64,
    ru_minflt: i64,
    rest: [i64; 9],
}

extern "C" {
    fn getrusage(who: i32, usage: *mut libc_rusage) -> i32;
}

fn report(label: i64, t: Option<(Instant, i64)>) -> String {
    let (ms, flt) = match t {
        Some((t0, f0)) => (t0.elapsed().as_secs_f64() * 1e3, minflt() - f0),
        None => (0.0, minflt()),
    };
    format!("{} {:.3} {} {} {}", label, ms, flt, status_kib("VmRSS:"), status_kib("VmHWM:"))
}

pub fn rs_gen(k: i64) -> Vec<i64> {
    (0..k).collect()
}

pub fn rs_len(xs: &[i64]) -> i64 {
    xs.len() as i64
}

pub fn rs_stats(n: i64) -> String {
    report(n, None)
}

// one buffer grown to n MiB by appending 4 KiB at a time
pub fn rs_grow(mib: i64) -> String {
    let t = (Instant::now(), minflt());
    let chunk = "A".repeat(4096);
    let mut s = String::new();
    for _ in 0..(mib * 256) {
        s.push_str(&chunk);
    }
    let n = s.len() as i64;
    drop(s);
    report(n, Some(t))
}

// reps buffers of kib KiB, each made, filled and dropped
pub fn rs_churn(kib: i64, reps: i64) -> String {
    let t = (Instant::now(), minflt());
    let mut acc = 0i64;
    for r in 0..reps {
        let mut v: Vec<u8> = Vec::with_capacity((kib * 1024) as usize);
        v.resize((kib * 1024) as usize, r as u8);
        acc += v[v.len() / 2] as i64;
    }
    report(acc, Some(t))
}

// mib blocks of 1 MiB kept, then dropped: the memory a pool holds after a peak
pub fn rs_peak(mib: i64) -> i64 {
    let mut keep: Vec<Vec<u8>> = Vec::new();
    let mut small: Vec<Box<[u8; 64]>> = Vec::new();
    for i in 0..mib {
        keep.push(vec![i as u8; 1 << 20]);
        small.push(Box::new([0u8; 64]));
    }
    let n = keep.iter().map(|v| v[0] as i64).sum::<i64>();
    drop(keep);
    std::mem::forget(small);
    n
}

// reps rounds of 64 buffers of 1..kib KiB (sizes vary), filled, then dropped
pub fn rs_mixed(kib: i64, reps: i64) -> String {
    let t = (Instant::now(), minflt());
    let mut seed: u64 = 1;
    let mut acc = 0i64;
    for _ in 0..reps {
        let mut bufs: Vec<Vec<u8>> = Vec::with_capacity(64);
        for _ in 0..64 {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            let n = 1024 * (1 + (seed >> 33) as usize % kib as usize);
            let mut v: Vec<u8> = Vec::with_capacity(n);
            v.resize(n, 1);
            bufs.push(v);
        }
        acc += bufs.iter().map(|v| v[v.len() / 2] as i64).sum::<i64>();
    }
    report(acc, Some(t))
}
