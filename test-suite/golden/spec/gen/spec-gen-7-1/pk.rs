pub fn packVec(xs: &[f64]) -> ndarray::Array1<f64> { ndarray::Array1::from(xs.to_vec()) }
pub fn unpackVec(a: &ndarray::Array1<f64>) -> Vec<f64> { a.to_vec() }
