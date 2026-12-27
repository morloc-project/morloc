// No PartialEq: a match asks for none.
#[derive(Clone, Copy)]
pub enum Color {
    Red = 0,
    Green = 1,
    Blue = 2,
    Grey = 3,
}

pub fn pick(i: i64) -> Color {
    match i {
        0 => Color::Red,
        1 => Color::Green,
        _ => Color::Blue,
    }
}

pub fn count(cs: &[Color]) -> i64 {
    cs.iter().filter(|c| matches!(c, Color::Blue)).count() as i64
}
