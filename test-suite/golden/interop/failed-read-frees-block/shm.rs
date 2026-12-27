/// Bytes of shared memory this process maps.
pub fn mapped(_after: &[i64]) -> i64 {
    std::fs::read_to_string("/proc/self/smaps")
        .unwrap_or_default()
        .lines()
        .filter(|l| l.contains("/dev/shm/"))
        .filter_map(|l| l.split_whitespace().next()?.split_once('-'))
        .map(|(a, b)| i64::from_str_radix(b, 16).unwrap() - i64::from_str_radix(a, 16).unwrap())
        .sum()
}

/// A long list that fails to decode only at its last element.
pub fn text(n: i64) -> String {
    format!("[{}99999999999999999999999]", "1,".repeat(n as usize))
}

pub fn size(xs: &[i64]) -> i64 {
    xs.len() as i64
}
