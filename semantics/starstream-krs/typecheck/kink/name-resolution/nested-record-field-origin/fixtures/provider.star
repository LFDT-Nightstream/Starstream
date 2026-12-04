struct Inner { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
struct Outer { inner: Holder, ordinal: i64 }
