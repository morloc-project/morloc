//! ENC-16: an alphabet check alone, against the byte-at-a-time check and
//! memcpy. Prints one `series<TAB>ns per byte` line per measurement.

use morloc_runtime_types::schema::parse_schema;
use std::hint::black_box;
use std::time::Instant;

/// The best time of `reps` samples of `f`, each sample `f` run enough
/// times to cover at least 4 MiB of `bytes`, per run of `f`.
fn best(reps: usize, bytes: usize, mut f: impl FnMut() -> usize) -> f64 {
    let rounds = ((4 << 20) / bytes).max(1);
    let mut b = f64::MAX;
    for _ in 0..reps {
        let t = Instant::now();
        for _ in 0..rounds {
            black_box(f());
        }
        b = b.min(t.elapsed().as_secs_f64() / rounds as f64);
    }
    b
}

fn main() {
    let quick = std::env::args().any(|a| a == "--quick");
    let dram = if quick { 8 << 20 } else { 256 << 20 };
    for (name, schema, symbols) in [("ascii", "A4ACGT", b"ACGT".to_vec()), ("general", "A2%F0%F1", vec![0xf0, 0xf1])] {
        let set = parse_schema(schema).unwrap().alphabet_set();
        let scan = set.scan();
        assert_eq!(scan.is_ascii(), name == "ascii");
        let data: Vec<u8> = (0..dram).map(|i| symbols[(i * 7 + i / 3) % symbols.len()]).collect();
        let mut dst = vec![0u8; dram];
        let mut out = |series: String, secs: f64, bytes: usize| println!("{series}\t{:.5}", secs * 1e9 / bytes as f64);
        for (level, size, reps) in [("l1", 16 << 10, 50), ("l2", 256 << 10, 50), ("dram", dram, 5)] {
            let d = &data[..size];
            out(format!("{name}.{level}.scan"), best(reps, size, || scan.first_outside(black_box(d)).unwrap_or(0)), size);
            out(format!("{name}.{level}.bytewise"), best(reps.min(20), size, || d.iter().position(|&b| !set.has(b)).unwrap_or(0)), size);
            if name == "ascii" {
                let dd = &mut dst[..size];
                out(format!("{level}.memcpy"), best(reps, size, || {
                    dd.copy_from_slice(black_box(d));
                    usize::from(dd[0])
                }), size);
            }
        }
        for len in [20usize, 150, 1000] {
            let total = (256 << 10) / len * len;
            let reads = &data[..total];
            out(format!("{name}.reads{len}.scan"), best(50, total, || {
                reads.chunks_exact(len).map(|r| scan.first_outside(black_box(r)).unwrap_or(0)).sum()
            }), total);
            out(format!("{name}.reads{len}.bytewise"), best(20, total, || {
                reads.chunks_exact(len).map(|r| r.iter().position(|&b| !set.has(b)).unwrap_or(0)).sum()
            }), total);
        }
    }
}
