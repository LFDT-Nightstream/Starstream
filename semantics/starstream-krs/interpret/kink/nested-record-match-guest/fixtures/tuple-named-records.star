struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { pair: (Inner, Inner) }
abi Observations { event Value(value: i64); }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { pair: (Other { flag: true, value: left }, Inner { flag: _, value: right }) } => { left * 10 + right },
        _ => { -9 },
    }
}

test "Observe" {
    emit Value(choose(Holder { pair: (Inner { flag: true, value: 5 }, Inner { flag: false, value: 7 }) }));
    emit Value(choose(Holder { pair: (Inner { flag: false, value: 2 }, Inner { flag: true, value: 8 }) }));
}
