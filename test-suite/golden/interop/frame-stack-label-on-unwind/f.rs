pub fn boom(x: i64) -> i64 {
    if x == 0 {
        panic!("boom");
    }
    x
}

// Calls f on 0 and discards its failure.
pub fn attempt(f: impl Fn(&i64) -> i64) -> i64 {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(&0))) {
        Ok(v) => v,
        Err(_) => -1,
    }
}

// Calls f on 0 and names the payload of its failure.
pub fn catch_payload(f: impl Fn(&i64) -> i64) -> String {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(&0))) {
        Ok(_) => "returned".to_string(),
        Err(p) if p.is::<&'static str>() => "a str".to_string(),
        Err(p) if p.is::<String>() => "a String".to_string(),
        Err(p) if p.is::<::rustmorloc::MorlocThrow>() => "a MorlocThrow".to_string(),
        Err(_) => "another payload".to_string(),
    }
}

pub fn call_it(f: impl Fn(&i64) -> i64) -> i64 {
    f(&0)
}
