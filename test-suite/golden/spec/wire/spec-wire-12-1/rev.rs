pub fn rev(xs: &[u8]) -> Vec<u8> {
    xs.iter().rev().copied().collect()
}
