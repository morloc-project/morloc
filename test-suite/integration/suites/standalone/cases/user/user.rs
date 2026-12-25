pub fn runs_a_program(text: &str) -> String {
    let mut said = String::new();
    for _ in 0..50 {
        let out = std::process::Command::new("echo").arg(text).output().expect("the program's own child is its to wait for");
        assert!(out.status.success());
        said = String::from_utf8(out.stdout).unwrap().trim().to_string();
    }
    said
}

#[inline(never)]
fn deeper(n: i64, pad: &mut [u8; 4096]) -> i64 {
    pad[(n % 4096) as usize] = 1;
    let mut next = [pad[0]; 4096];
    if n == i64::MAX { 0 } else { deeper(n + 1, &mut next) + next[7] as i64 }
}

pub fn overflow(n: i64) -> i64 { deeper(n, &mut [0; 4096]) }

pub fn segfault(n: i64) -> i64 { unsafe { std::ptr::read_volatile(std::hint::black_box(n) as *const i64) } }

/// Copies `n` bytes from address 8 with the C library's routine.
#[inline(never)]
pub fn copies(n: i64) -> i64 {
    let mut to = vec![0u8; n as usize];
    unsafe { std::ptr::copy_nonoverlapping(std::hint::black_box(8usize) as *const u8, to.as_mut_ptr(), n as usize) };
    std::hint::black_box(&to)[0] as i64
}

/// The same with the routine for overlapping blocks.
#[inline(never)]
pub fn shifts(n: i64) -> i64 {
    let mut to = vec![0u8; n as usize];
    unsafe { std::ptr::copy(std::hint::black_box(8usize) as *const u8, to.as_mut_ptr(), n as usize) };
    std::hint::black_box(&to)[0] as i64
}

pub fn leaves(status: i64) -> i64 { std::process::exit(status as i32) }

extern "C" {
    fn fork() -> i32;
    fn waitpid(pid: i32, status: *mut i32, options: i32) -> i32;
}

fn in_a_child(work: impl FnOnce()) -> i64 {
    unsafe {
        let pid = fork();
        if pid == 0 {
            work();
            std::process::exit(0);
        }
        let mut status = 0;
        waitpid(pid, &mut status, 0);
        ((status >> 8) & 0xff) as i64
    }
}

pub fn forked_exit(status: i64) -> i64 { in_a_child(|| std::process::exit(status as i32)) }

pub fn forks_and_grows(n: i64) -> i64 {
    in_a_child(|| {
        let v: Vec<i64> = vec![1; n as usize];
        std::hint::black_box(&v);
    })
}

pub fn sizes(n: i64) -> Vec<i64> { (0..n).collect() }

pub fn panics(n: i64) -> i64 { if n >= 0 { panic!("as asked") } else { n } }

pub fn nap(ms: i64) -> i64 {
    std::thread::sleep(std::time::Duration::from_millis(ms as u64));
    ms
}

pub fn lines(xs: &[i64]) -> String { xs.iter().map(|x| format!("{x}\n")).collect() }

pub fn table(n: i64) -> rustmorloc::arrow_array::RecordBatch {
    use rustmorloc::arrow_array::{ArrayRef, Int64Array, RecordBatch};
    let column: ArrayRef = std::sync::Arc::new(Int64Array::from_iter_values(0..n));
    RecordBatch::try_from_iter([("n", column)]).unwrap()
}
