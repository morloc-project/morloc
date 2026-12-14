use crate::mlc::types::local::main::Node;

pub fn size(k: i64, _n: &Node) -> i64 {
    k + 1
}

pub fn ident<T: Clone>(x: &T) -> T {
    x.clone()
}

pub fn call<F: Fn(&i64) -> Node>(f: F, k: i64) -> Node {
    f(&k)
}

pub fn apply<F: Fn(&i64) -> Node>(f: F, k: i64) -> i64 {
    let n = f(&k);
    match &n {
        Node::Node(b) => (b.1.f)(&n),
    }
}
