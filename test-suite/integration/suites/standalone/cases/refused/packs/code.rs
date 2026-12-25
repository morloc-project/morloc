#[derive(Clone)]
pub struct Boxed(i64);

pub fn wrap(x: i64) -> Boxed {
    Boxed(x)
}

pub fn unwrap(x: &Boxed) -> i64 {
    x.0
}
