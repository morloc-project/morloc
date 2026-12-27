#[derive(Clone)]
pub enum Chain { End, Link(i64, Box<Chain>) }
pub fn mkChain(n: i64) -> Chain { Chain::Link(n, Box::new(Chain::End)) }
pub fn keyChain(c: &Chain) -> i64 { match c { Chain::Link(n, _) => *n, Chain::End => 0 } }
