//! Sums.
#![allow(dead_code)]
use std::collections::VecDeque;
mod util;
type Result = i64;
macro_rules! twice { ($e:expr) => { 2 * $e } }
#[derive(Clone, Debug)]
pub struct Pt { pub x: i64 }
fn helper(xs: &[i64]) -> Result { VecDeque::from(xs.to_vec()).iter().sum() }
fn main() {}
pub fn total(xs: &[i64]) -> i64 { helper(xs) }
pub fn mkBox(n: i64) -> Pt { Pt { x: twice!(n) } }
pub fn Boxed(n: i64) -> Pt { Pt { x: util::ten(n) } }
