use std::sync::atomic::{AtomicUsize, Ordering};

static NOTED: AtomicUsize = AtomicUsize::new(0);

#[derive(Clone)]
pub struct Span {
    pub at: usize,
    pub off: isize,
    pub r#box: Box<usize>,
}

pub fn count(s: &str) -> usize { s.len() }
pub fn same_size(n: usize) -> usize { n }
pub fn same_offset(n: isize) -> isize { n }
pub fn position(xs: &[usize], x: usize) -> Option<usize> { xs.iter().position(|y| *y == x) }
pub fn is_noted_size(xs: &[usize]) -> usize { (xs.as_ptr() as usize == NOTED.load(Ordering::SeqCst)) as usize }
pub fn is_noted(xs: &[u64]) -> usize { (xs.as_ptr() as usize == NOTED.load(Ordering::SeqCst)) as usize }
pub fn sort_sizes(mut xs: Vec<usize>) -> Vec<usize> {
    xs.sort();
    xs
}
pub fn mk_sizes(n: usize) -> Vec<usize> {
    let xs: Vec<usize> = (0..n).collect();
    NOTED.store(xs.as_ptr() as usize, Ordering::SeqCst);
    xs
}
pub fn is_same(xs: Vec<usize>) -> usize { (xs.as_ptr() as usize == NOTED.load(Ordering::SeqCst)) as usize }
pub fn add_sizes(a: usize, b: usize) -> usize { a + b }
pub fn span_end(s: &Span) -> usize { s.at + *s.r#box }
pub fn plain_sum(xs: &[u64]) -> u64 { xs.iter().sum() }
pub fn produce<F: Fn(&Vec<u64>)>(n: u64, sink: F) {
    for i in 0..n {
        sink(&vec![i]);
    }
}
pub fn join(acc: usize, xs: &[usize]) -> usize { acc + xs.iter().sum::<usize>() }
