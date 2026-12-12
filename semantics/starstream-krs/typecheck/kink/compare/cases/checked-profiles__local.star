struct Reading {
    amount: i64,
}

struct Response {
    valid: bool,
}

abi Observer {
    effect Read(input: Reading, count: i64) -> Response;
}

script fn run(value: Reading, n: i64) -> Response {
    raise Read(value, n)
}
