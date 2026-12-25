pub fn forward(fs: &[std::sync::Arc<dyn Fn(&i64) -> i64 + Send + Sync>]) -> Vec<std::sync::Arc<dyn Fn(&i64) -> i64 + Send + Sync>> {
    fs.to_vec()
}
