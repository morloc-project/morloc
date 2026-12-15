use std::cell::Cell;

thread_local! {
    static MADE: Cell<usize> = const { Cell::new(0) };
}

pub fn rs_pair(s: &str, reps: i64) -> (String, String) {
    let t = s.repeat(reps as usize);
    MADE.with(|m| m.set(t.as_ptr() as usize));
    (t, "tag".to_string())
}

pub fn rs_made(s: String) -> bool {
    MADE.with(|m| m.get() == s.as_ptr() as usize)
}

pub fn rs_len(s: &str) -> i64 {
    s.len() as i64
}
