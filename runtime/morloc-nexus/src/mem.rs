//! SOLO-15: memory routines that stand in for the C library's in a static
//! executable.

std::arch::global_asm!(include_str!("mem/x86_64.s"), options(att_syntax));

// The routines go in as a group, under every name the C library's have.
#[cfg(all(feature = "standalone", target_env = "musl"))]
std::arch::global_asm!(
    ".globl memcpy, memmove, memcmp, bcmp",
    ".type memcpy,@function",
    ".type memmove,@function",
    ".type memcmp,@function",
    ".type bcmp,@function",
    ".set memcpy, morloc_memcpy",
    ".set memmove, morloc_memmove",
    ".set memcmp, morloc_memcmp",
    ".set bcmp, morloc_memcmp",
);

#[cfg(test)]
mod tests {
    use std::ffi::c_void;
    use std::hint::black_box;

    type Copy = unsafe extern "C" fn(*mut c_void, *const c_void, usize) -> *mut c_void;
    type Compare = unsafe extern "C" fn(*const c_void, *const c_void, usize) -> i32;

    extern "C" {
        fn morloc_memcpy(to: *mut c_void, from: *const c_void, n: usize) -> *mut c_void;
        fn morloc_memmove(to: *mut c_void, from: *const c_void, n: usize) -> *mut c_void;
        fn morloc_memcmp(a: *const c_void, b: *const c_void, n: usize) -> i32;
    }

    const PAGE: usize = 4096;

    /// Writable pages between two that no access survives.
    struct Fenced {
        base: *mut u8,
        len: usize,
    }

    impl Fenced {
        fn new(len: usize) -> Fenced {
            let len = len.next_multiple_of(PAGE);
            unsafe {
                let base = libc::mmap(std::ptr::null_mut(), len + 2 * PAGE, libc::PROT_NONE, libc::MAP_PRIVATE | libc::MAP_ANONYMOUS, -1, 0);
                assert_ne!(base, libc::MAP_FAILED);
                let base = (base as *mut u8).add(PAGE);
                assert_eq!(libc::mprotect(base as *mut c_void, len, libc::PROT_READ | libc::PROT_WRITE), 0);
                Fenced { base, len }
            }
        }

        // Volatile, so that no loop here is compiled into a call of a routine
        // under test.
        fn put(&self, at: usize, byte: u8) {
            assert!(at < self.len);
            unsafe { self.base.add(at).write_volatile(byte) }
        }

        fn get(&self, at: usize) -> u8 {
            assert!(at < self.len);
            unsafe { self.base.add(at).read_volatile() }
        }
    }

    impl Drop for Fenced {
        fn drop(&mut self) {
            unsafe { libc::munmap(self.base.sub(PAGE) as *mut c_void, self.len + 2 * PAGE) };
        }
    }

    fn pattern(i: usize) -> u8 {
        (i.wrapping_mul(167) ^ (i >> 8).wrapping_mul(59) ^ 0x5a) as u8
    }

    /// Copies `n` bytes between two places of one fenced block and compares
    /// the bytes near the destination with a copy made byte by byte.
    fn copied(copy: Copy, mem: &Fenced, to: usize, from: usize, n: usize) {
        let near = to.saturating_sub(64)..(to + n + 64).min(mem.len);
        let touched = near.start.min(from)..near.end.max(from + n);
        for i in touched.clone() {
            mem.put(i, pattern(i));
        }
        let got = unsafe { black_box(copy)(mem.base.add(to) as *mut c_void, mem.base.add(from) as *const c_void, n) };
        assert_eq!(got as *mut u8, unsafe { mem.base.add(to) }, "the result of a copy of {n} bytes from {from} to {to}");
        for i in near {
            let want = if (to..to + n).contains(&i) { pattern(i - to + from) } else { pattern(i) };
            assert_eq!(mem.get(i), want, "byte {i} after a copy of {n} bytes from {from} to {to}");
        }
    }

    fn sizes() -> impl Iterator<Item = usize> {
        (0..=300).chain([383, 384, 385, 511, 512, 513, 1000, 1023, 1024, 1025, 2047, 2049, 4095, 4096, 4097])
    }

    fn apart(copy: Copy) {
        let mem = Fenced::new(4 * PAGE);
        for n in sizes() {
            for offset in 0..32 {
                // The source ends at one fence, or the destination does, or
                // either begins at the other.
                let (low, high) = (offset, mem.len - n - offset);
                copied(copy, &mem, low, mem.len - n, n);
                copied(copy, &mem, mem.len - n, low, n);
                copied(copy, &mem, 0, high, n);
                copied(copy, &mem, high, 0, n);
            }
        }
    }

    #[test]
    fn memcpy_copies_what_a_loop_does_and_touches_nothing_else() {
        apart(morloc_memcpy);
        let mem = Fenced::new(PAGE);
        for n in sizes().filter(|n| *n <= PAGE) {
            // Compilers emit a copy of a block onto itself.
            copied(morloc_memcpy, &mem, 0, 0, n);
            copied(morloc_memcpy, &mem, mem.len - n, mem.len - n, n);
        }
    }

    #[test]
    fn memmove_copies_what_a_loop_does_and_touches_nothing_else() {
        apart(morloc_memmove);
    }

    #[test]
    fn memmove_copies_blocks_that_overlap_by_any_amount() {
        let mem = Fenced::new(2 * PAGE);
        for n in sizes().filter(|n| *n <= 1025) {
            for shift in (0..=80).chain([127, 128, 129, 255, 256, 257, 511]).filter(|s| *s <= n) {
                for at in [0, 1, 15, 31] {
                    copied(morloc_memmove, &mem, at, at + shift, n);
                    copied(morloc_memmove, &mem, at + shift, at, n);
                }
                let end = mem.len - n;
                copied(morloc_memmove, &mem, end - shift, end, n);
                copied(morloc_memmove, &mem, end, end - shift, n);
            }
        }
    }

    #[test]
    fn large_blocks_are_copied() {
        let mem = Fenced::new(5 << 20);
        for n in [65_535, 65_536, 1 << 20, (2 << 20) + 13] {
            for (a, b) in [(0, mem.len - n), (7, mem.len - n - 3)] {
                for copy in [morloc_memcpy as Copy, morloc_memmove] {
                    copied(copy, &mem, a, b, n);
                    copied(copy, &mem, b, a, n);
                }
            }
            for shift in [1, 31, 4096, n / 2] {
                copied(morloc_memmove, &mem, 5, 5 + shift, n);
                copied(morloc_memmove, &mem, 5 + shift, 5, n);
            }
        }
    }

    #[test]
    fn memcmp_orders_by_the_first_bytes_that_differ() {
        let compare = |a: &Fenced, at: usize, b: &Fenced, bt: usize, n: usize| unsafe {
            black_box(morloc_memcmp as Compare)(a.base.add(at) as *const c_void, b.base.add(bt) as *const c_void, n).signum()
        };
        let (a, b) = (Fenced::new(2 * PAGE), Fenced::new(2 * PAGE));
        for n in sizes() {
            for (at, bt) in [(0, 0), (1, 0), (0, 15), (a.len - n, b.len - n), (a.len - n, 3), (5, b.len - n)] {
                for i in 0..n {
                    a.put(at + i, pattern(i));
                    b.put(bt + i, pattern(i));
                }
                // What lies past the blocks is not theirs.
                if at + n < a.len {
                    a.put(at + n, 1);
                }
                if bt + n < b.len {
                    b.put(bt + n, 2);
                }
                assert_eq!(compare(&a, at, &b, bt, n), 0, "{n} equal bytes");
                let step = if n <= 300 { 1 } else { 37 };
                for i in (0..n).step_by(step).chain(n.checked_sub(1)) {
                    // Bytes compare unsigned, and a later difference that
                    // points the other way does not count.
                    for (x, y, want) in [(0x7f, 0x80, -1), (0xff, 0x00, 1)] {
                        a.put(at + i, x);
                        b.put(bt + i, y);
                        if i + 1 < n {
                            a.put(at + n - 1, y);
                            b.put(bt + n - 1, x);
                        }
                        assert_eq!(compare(&a, at, &b, bt, n), want, "{n} bytes that differ at {i}");
                        for k in [i, n - 1] {
                            a.put(at + k, pattern(k));
                            b.put(bt + k, pattern(k));
                        }
                    }
                }
            }
        }
    }
}
