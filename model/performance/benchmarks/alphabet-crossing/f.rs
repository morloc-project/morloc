pub fn mk<T: Clone>(n: i64, x: &T) -> Vec<T> { vec![x.clone(); n as usize] }
pub fn len<T>(xs: &Vec<T>) -> i64 { xs.len() as i64 }
