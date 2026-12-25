use crate::mlc::types::local::main::Base;
use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::atomic::{AtomicI64, Ordering::SeqCst};

static BIG: AtomicI64 = AtomicI64::new(0);

struct Counting;
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, l: Layout) -> *mut u8 {
        if l.size() > 1_000_000 {
            BIG.fetch_add(1, SeqCst);
        }
        System.alloc(l)
    }
    unsafe fn dealloc(&self, p: *mut u8, l: Layout) {
        System.dealloc(p, l)
    }
}
#[global_allocator]
static A: Counting = Counting;

fn big() -> f64 { BIG.swap(0, SeqCst) as f64 }

pub fn sum_ref(xs: &[f64]) -> Vec<f64> { vec![xs.iter().sum(), big()] }
pub fn sum_val(xs: Vec<f64>) -> Vec<f64> { vec![xs.iter().sum(), big()] }
pub fn both(a: &[f64], b: Vec<f64>) -> Vec<f64> { vec![a.iter().sum::<f64>() + b.iter().sum::<f64>(), big()] }
pub fn pick(x: f64, xs: &[f64]) -> Vec<f64> { vec![x, xs.iter().sum(), big()] }
pub fn allocs(r: &[f64]) -> f64 { r[1] }
pub fn text_ref(s: &str) -> Vec<i64> { vec![s.chars().count() as i64, big() as i64] }
pub fn text_val(s: String) -> Vec<i64> { vec![s.chars().count() as i64, big() as i64] }
pub fn text_two(a: &str, b: String) -> Vec<i64> { vec![a.len() as i64 + b.len() as i64, big() as i64] }
pub fn count_a(xs: &[Base]) -> Vec<i64> { vec![xs.iter().filter(|b| matches!(b, Base::A)).count() as i64, big() as i64] }
pub fn size_of_any<A>(_: &A) -> i64 { std::mem::size_of::<A>() as i64 }
pub fn ints_ref(xs: &[i64]) -> i64 { xs.iter().sum() }
