struct Reading { amount: i64 }
struct Response { amount: i64 }

abi Effects {
    effect Read(input: Reading) -> Response;
}

abi Observations {
    event Value(value: i64);
}

test "Observe nominal effect" {
    try {
        let response = raise Read(Reading { amount: 40 });
        emit Value(response.amount);
    } with Read(input) {
        emit Value(input.amount);
        Response { amount: input.amount + 2 }
    }
}
