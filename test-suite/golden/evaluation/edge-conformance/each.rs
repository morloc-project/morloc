pub fn each<A, F: Fn(&A) -> String>(f: F, xs: &[A]) -> Vec<String> { xs.iter().map(|x| f(x)).collect() }
