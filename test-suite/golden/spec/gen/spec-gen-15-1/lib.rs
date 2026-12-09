use crate::mlc::types::local::main::DNA;

pub fn gc_count(xs: &Vec<DNA>) -> i64 {
    DNA::as_bytes(xs).iter().filter(|&&b| b == b'G' || b == b'C').count() as i64
}

pub fn from_text(s: &String) -> (Vec<DNA>, i64) {
    match DNA::from_bytes(s.as_bytes()) {
        Ok(xs) => (xs.to_vec(), -1),
        Err(i) => (Vec::new(), i as i64),
    }
}
