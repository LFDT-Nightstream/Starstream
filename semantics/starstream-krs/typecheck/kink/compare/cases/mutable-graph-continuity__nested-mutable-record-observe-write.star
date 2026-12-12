struct Payload {
    count: i64,
    enabled: bool,
}

abi Effects {
    effect Outer() -> i64;
    effect Inner() -> i64;
}

script fn run() -> i64 {
    let mut payload = Payload { count: 7, enabled: true };
    let mut result = 0;
    try {
        result = raise Outer();
    } with Outer() {
        let mut inner = 0;
        try {
            inner = raise Inner();
        } with Inner() {
            let before = payload;
            payload = Payload { count: before.count + 1, enabled: false };
            before.count
        }
        inner
    }
    result * 100 + payload.count
}
