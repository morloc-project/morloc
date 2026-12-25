use crate::mlc::types::local::main::Dna;
use std::cell::Cell;

thread_local! {
    static MADE: Cell<usize> = const { Cell::new(0) };
}

pub fn rs_text(s: &str, reps: i64) -> String {
    let t = s.repeat(reps as usize);
    MADE.with(|m| m.set(t.as_ptr() as usize));
    t
}

pub fn rs_seq(s: &str, reps: i64) -> Vec<Dna> {
    let v = Dna::from_bytes(s.repeat(reps as usize).as_bytes()).expect("a DNA string").to_vec();
    MADE.with(|m| m.set(v.as_ptr() as usize));
    v
}

pub fn rs_made<T>(xs: &[T]) -> bool {
    MADE.with(|m| m.get() == xs.as_ptr() as usize)
}

pub fn rs_size<T>(xs: &[T]) -> i64 {
    xs.len() as i64
}

pub fn rs_bytes(s: &str, reps: i64) -> Vec<u8> {
    let v = s.repeat(reps as usize).into_bytes();
    MADE.with(|m| m.set(v.as_ptr() as usize));
    v
}
