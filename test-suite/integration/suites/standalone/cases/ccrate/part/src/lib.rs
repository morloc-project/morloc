extern "C" {
    fn part_answer(x: i64) -> i64;
}

pub fn answer(x: i64) -> i64 {
    unsafe { part_answer(x) }
}
