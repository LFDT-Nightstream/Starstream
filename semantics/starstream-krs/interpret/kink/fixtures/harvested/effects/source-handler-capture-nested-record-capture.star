struct Payload {
    count: i64,
    enabled: bool,
}

abi Effects {
    effect Outer() -> i64;
    effect Inner() -> i64;
}

script fn run() -> i64 {
    let payload = Payload { count: 7, enabled: true };
    let mut result = 0;
    try {
        result = raise Outer();
    } with Outer() {
        let mut inner = 0;
        try {
            inner = raise Inner();
        } with Inner() {
            let enabled = payload.enabled;
            if (enabled) { payload.count } else { 0 }
        }
        inner
    }
    result
}
