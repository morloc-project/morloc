use crate::mlc::types::local::main::Bag;
use crate::mlc::types::std::time::TimeParse;
pub fn fmtLen(t: &TimeParse) -> i64 { t.format.len() as i64 + t.year as i64 }
pub fn total(b: &Bag) -> i64 { b.xs.iter().sum::<i64>() + b.label.len() as i64 }
