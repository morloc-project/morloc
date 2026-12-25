pub fn roll(x: i64) -> i64 {
    x
}

pub fn neg(x: i64) -> i64 {
    -x
}

pub fn add(x: i64, y: i64) -> i64 {
    x + y
}

pub fn work(x: i64) -> i64 {
    eprintln!("work");
    x
}

pub fn boom(_x: i64) -> i64 {
    panic!("native")
}

pub fn touch(_x: i64) {}
