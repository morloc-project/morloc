use crate::mlc::types::local::main::Node;

pub fn size(k: i64, _n: &Node) -> i64 {
    k + 1
}

pub fn ident<T: Clone>(x: &T) -> T {
    x.clone()
}
