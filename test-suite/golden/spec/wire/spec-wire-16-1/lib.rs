pub fn bytes_sum(xs: &[u8]) -> i64 {
    xs.iter().map(|x| i64::from(*x)).sum()
}

pub fn text_len(s: &str) -> i64 {
    s.len() as i64
}
