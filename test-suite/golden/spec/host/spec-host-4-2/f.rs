pub fn feed<S: Fn(&Vec<i64>) -> R, R>(k: i64, p: &String, sink: S) { sink(&vec![k, p.len() as i64]); }
pub fn put(xs: &[i64]) { println!("{}", xs[0] + xs[1]); }
pub fn feed_all<S: Fn(&Vec<i64>) -> R, R>(p: &String, sink: S) { sink(&vec![1, p.len() as i64]); }
