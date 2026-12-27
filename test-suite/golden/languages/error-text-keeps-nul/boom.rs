pub fn boom(n: i64) -> i64 {
    if n > 0 {
        panic!("bad\0record {n}");
    }
    n
}
