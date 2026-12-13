fn compact(x: Holder) { x.method(); }
fn padded(x: Holder) { x.method (); }
fn access(x: Holder) { x.method }
fn chained() { Holder::new().method(); }
fn grouped(x: Holder) { (x.method)(); }
