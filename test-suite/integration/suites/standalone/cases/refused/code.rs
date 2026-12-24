pub fn three(x: i64) -> i64 {
    x
}

pub fn same<T: Clone>(x: &T) -> T {
    x.clone()
}
