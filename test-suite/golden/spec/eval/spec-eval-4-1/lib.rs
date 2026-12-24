pub fn boom(_x: i64) -> i64 {
    panic!("native")
}

pub fn add(x: i64, y: i64) -> i64 {
    x + y
}

pub fn total(p: (i64, i64)) -> i64 {
    p.0 + p.1
}

pub fn note(p: (i64, i64)) -> i64 {
    eprintln!("noted");
    p.1
}
