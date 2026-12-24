pub fn rd(path: &str) -> Vec<i64> {
    std::fs::read_to_string(path).unwrap().lines().map(|l| l.parse().unwrap()).collect()
}
pub fn both(a: &[i64], b: &[i64]) -> i64 { (a.len() + b.len()) as i64 }
