struct Inner { value: i64 } struct Outer { inner: Inner } fn f(p: Outer) -> i64 { disclose(p).inner.value }
