#[derive(Clone, Copy)]
pub enum Strand { Plus, None }
pub use Strand::*;
pub struct Vec;
pub struct String;
pub struct Box;
pub type Result = i64;
pub trait Fn {}
pub fn drop() {}
pub fn lens(xs: &[std::string::String]) -> std::vec::Vec<i64> { xs.iter().map(|x| x.len() as i64).collect() }
pub fn opt(n: i64) -> Option<std::string::String> { if n > 0 { Some(n.to_string()) } else { Option::None } }
pub fn made(n: i64) -> std::result::Result<i64, std::string::String> { if n > 0 { Ok(n) } else { Err("no".to_string()) } }
