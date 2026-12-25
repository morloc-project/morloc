use crate::mlc::types::local::main::Color;

#[derive(Clone)]
pub struct Inner {
    pub ys: P<Vec<i64>>,
    pub tag: P<String>,
}

#[derive(Clone)]
pub struct Held {
    pub xs: P<Vec<f64>>,
    pub name: P<String>,
    pub n: P<i64>,
    pub flag: P<bool>,
    pub color: P<Color>,
    pub pair: P<(i64, String)>,
    pub opt: Option<P<Vec<f64>>>,
    pub inner: P<Inner>,
    pub rows: P<Vec<Inner>>,
}

pub fn sum_ref(xs: &[f64]) -> f64 { xs.iter().fold(0.0, |a, x| a + x) }
pub fn sum_val(xs: Vec<f64>) -> f64 { xs.iter().fold(0.0, |a, x| a + x) }
pub fn len_ref(s: &str) -> i64 { s.len() as i64 }
pub fn len_val(s: String) -> i64 { s.len() as i64 }
pub fn inc(n: i64) -> i64 { n + 1 }
pub fn weigh(h: &Held) -> i64 { h.xs.len() as i64 + h.name.len() as i64 }
pub fn tag_len(i: &Inner) -> i64 { i.tag.len() as i64 }

#[allow(clippy::useless_conversion)]
pub fn mk_held(n: i64) -> Held {
    Held {
        xs: vec![n as f64, 0.5].into(),
        name: "made".to_string().into(),
        n: n.into(),
        flag: true.into(),
        color: Color::Red.into(),
        pair: (n, "m".to_string()).into(),
        opt: Some(vec![n as f64].into()),
        inner: Inner { ys: vec![n].into(), tag: "mtag".to_string().into() }.into(),
        rows: Vec::new().into(),
    }
}
