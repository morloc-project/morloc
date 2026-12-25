pub fn chk(n: i64) -> i64 { eprintln!("note: chk"); if n < 1 { panic!("bad") } n }
pub fn act(a: i64, b: i64) -> i64 { eprintln!("note: act"); a + b }
pub fn done(n: i64) -> i64 { eprintln!("note: done"); n }
pub fn add(a: i64, b: i64) -> i64 { a + b }
pub fn inc(n: i64) -> i64 { n + 1 }
pub fn dec(n: i64) -> i64 { n - 1 }
