use crate::Pt;
use std::collections::VecDeque;
fn helper() -> VecDeque<i64> { VecDeque::from([7]) }
pub fn total<A>(_: &A) -> i64 { helper()[0] }
pub fn unBox(p: &Pt) -> i64 { p.x }
