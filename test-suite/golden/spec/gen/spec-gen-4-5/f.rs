use crate::mlc::types::local::geo::{Color, Pt};
pub fn score(p: &Pt) -> i64 {
    let c = Color::Green;
    p.x + p.y + if matches!(c, Color::Green) { 10 } else { 0 }
}
