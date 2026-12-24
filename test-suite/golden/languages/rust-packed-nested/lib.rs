#[derive(Clone)]
pub struct Bag<T>(pub Vec<T>);
#[derive(Clone)]
pub struct Tagged(pub String, pub Bag<i64>);

pub fn bag_pack<T: Clone>(xs: &[T]) -> Bag<T> { Bag(xs.to_vec()) }
pub fn bag_unpack<T: Clone>(b: &Bag<T>) -> Vec<T> { b.0.clone() }
pub fn tag_pack(t: &(String, Bag<i64>)) -> Tagged { Tagged(t.0.clone(), Bag(t.1.0.clone())) }
pub fn tag_unpack(t: &Tagged) -> (String, Bag<i64>) { (t.0.clone(), Bag(t.1.0.clone())) }

pub fn tagged(s: &str, n: i64) -> Tagged { Tagged(s.to_string(), Bag((0..n).collect())) }
pub fn many(n: i64) -> Vec<Tagged> { (1..=n).map(|i| tagged(&format!("t{}", i), i)).collect() }
pub fn perhaps(n: i64) -> Option<Tagged> { if n > 0 { Some(tagged("p", n)) } else { None } }
pub fn groups(n: i64) -> Vec<Vec<Tagged>> { (1..=n).map(many).collect() }
