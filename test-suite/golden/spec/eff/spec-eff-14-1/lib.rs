pub fn roll(n: i64) -> i64 {
    eprintln!("ran");
    if n > 100 {
        panic!("bad roll")
    }
    n + 100
}

pub fn withS(s: impl Fn() -> i64, n: i64) -> i64 {
    s() + n
}

pub fn look(n: i64) -> i64 {
    eprintln!("look");
    n
}
