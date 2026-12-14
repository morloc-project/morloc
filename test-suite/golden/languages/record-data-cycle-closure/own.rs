use crate::mlc::types::local::main::A;

pub fn size(k: i64, _a: &A) -> i64 {
    k + 1
}

pub fn ident<T: Clone>(x: &T) -> T {
    x.clone()
}
