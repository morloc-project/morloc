pub fn total(xs: &[i64]) -> i64 { xs.iter().sum() }
pub fn push_one(mut xs: Vec<i64>) -> Vec<i64> { xs.push(1); xs }
pub fn first_or<A: Clone>(d: &A, xs: &[A]) -> A { xs.first().cloned().unwrap_or_else(|| d.clone()) }
pub fn whole<A: Clone>(x: &A) -> A { x.clone() }
