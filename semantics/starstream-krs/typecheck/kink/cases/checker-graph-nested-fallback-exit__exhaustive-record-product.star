enum Only {
    Pick(i64),
}

struct Envelope {
    item: Only,
}

fn choose(flag: bool, input: Envelope) -> i64 {
    let (true, selected) = (flag, 42) else {
        let Envelope { item: Only::Pick(value) } = input;
        return value;
    };
    selected
}
