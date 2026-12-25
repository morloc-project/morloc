#[global_allocator]
static MINE: std::alloc::System = std::alloc::System;

pub fn three(x: i64) -> i64 {
    x
}
