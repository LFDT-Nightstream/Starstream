enum Reply {
    Value { payload: (i64, bool) },
    Missing,
}

abi Effects {
    effect Probe() -> Reply;
    event Read(value: i64);
}

test "Observe record tuple effect" {
    try {
        let reply = raise Probe();
        match reply {
            Reply::Value { payload: (amount, true) } => { emit Read(amount); },
            _ => { emit Read(0); },
        };
    } with Probe() {
        Reply::Value { payload: (42, true) }
    }
}
