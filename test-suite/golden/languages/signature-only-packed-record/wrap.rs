use crate::mlc_pool::local::main::Ops;

#[derive(Clone)]
pub struct MyWrap { pub v: i64 }

pub fn pack_wrap(x: i64) -> MyWrap { MyWrap { v: x } }
pub fn unpack_wrap(w: &MyWrap) -> i64 { w.v }

pub fn use_ops(o: &Ops, x: i64) -> i64 { (o.f)(&x).w.v }
