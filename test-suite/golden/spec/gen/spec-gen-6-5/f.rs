use crate::mlc::types::local::mlc::Job;
pub fn year(j: &Job) -> i64 { j.parse.year as i64 + j.n }
