pub fn fold2<A>(f: impl Fn(&A, &A) -> A, a: &A, b: &A) -> A { f(a, b) }

pub fn note(_n: i64) {}
