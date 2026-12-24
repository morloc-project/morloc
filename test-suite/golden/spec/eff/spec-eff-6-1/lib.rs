pub fn roll(n: i64) -> i64 {
    eprintln!("ran");
    if n > 100 {
        panic!("bad roll")
    }
    n + 100
}
