enum Shape { Plain }
enum Signal { Stop }
enum Color { Red }

abi Events {
    event Shape();
    effect Signal() -> i64;
}

fn separate() -> i64 {
    1
}
