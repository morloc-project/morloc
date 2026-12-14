pub fn rev(xs: &Vec<u8>) -> Vec<u8> {
    xs.iter().rev().copied().collect()
}
