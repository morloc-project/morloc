pub fn sized<F: Fn(&Vec<i64>)>(ns: &[i64], sink: F) {
    for &n in ns {
        sink(&(0..n).collect());
    }
}

pub fn texts<F: Fn(&Vec<Vec<String>>)>(sink: F) {
    sink(&vec![vec!["a".to_string(), "b".to_string()], vec![]]);
    sink(&vec![]);
    sink(&vec![vec!["c".to_string()]]);
}
