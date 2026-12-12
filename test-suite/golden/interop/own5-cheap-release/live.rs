use std::sync::atomic::{AtomicI64, Ordering};

static LIVE: AtomicI64 = AtomicI64::new(0);
static CLONES: AtomicI64 = AtomicI64::new(0);

// A payload counted while it is live; a clone is counted as a copy.
pub struct Payload {
    pub n: i64,
}

impl Drop for Payload {
    fn drop(&mut self) {
        LIVE.fetch_sub(1, Ordering::SeqCst);
    }
}

impl Clone for Payload {
    fn clone(&self) -> Payload {
        CLONES.fetch_add(1, Ordering::SeqCst);
        LIVE.fetch_add(1, Ordering::SeqCst);
        Payload { n: self.n }
    }
}

pub fn mk_payload(n: i64) -> Payload {
    LIVE.fetch_add(1, Ordering::SeqCst);
    Payload { n }
}

pub fn mk_u(_: i64) {}

// The payloads live when it is called.
pub fn live_u(_: ()) -> i64 {
    LIVE.load(Ordering::SeqCst)
}

// 1000 times the payloads live when it is called, plus k.
pub fn live_i(k: i64) -> i64 {
    1000 * LIVE.load(Ordering::SeqCst) + k
}

// 1000 times v, plus the payload copies made so far.
pub fn copies(v: i64) -> i64 {
    1000 * v + CLONES.load(Ordering::SeqCst)
}
