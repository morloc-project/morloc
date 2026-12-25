use crate::mlc::types::local::main::Dna;

pub fn make_batch(n: i64, len: i64, k: i64) -> Vec<Vec<Dna>> {
    let sym = [Dna::A, Dna::C, Dna::G, Dna::T];
    (0..n as usize)
        .map(|i| (0..len as usize).map(|j| sym[(i * 7 + j + k as usize) & 3]).collect())
        .collect()
}

pub fn make_bytes(n: i64, len: i64, k: i64) -> Vec<Vec<u8>> {
    let sym = *b"ACGT";
    (0..n as usize)
        .map(|i| (0..len as usize).map(|j| sym[(i * 7 + j + k as usize) & 3]).collect())
        .collect()
}

pub fn total<T>(xs: &[Vec<T>]) -> i64 {
    xs.iter().map(|x| x.len() as i64).sum()
}
