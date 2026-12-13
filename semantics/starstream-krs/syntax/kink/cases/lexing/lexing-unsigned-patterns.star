
script fn patterns(value: i64) {
    match value {
        0 => { return; },
        0xA => { return; },
        0o7 => { return; },
        0b1 => { return; },
    }
}
