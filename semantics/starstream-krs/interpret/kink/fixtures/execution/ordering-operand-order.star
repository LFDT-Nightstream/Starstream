abi Ordering {
    event Seen(id: i32);
}

fn marked(id: i32, value: bool) -> bool {
    emit Seen(id);
    value
}

script fn example() -> bool {
    let negative: i8 = -1;
    let zero: i8 = 0;
    let below_high_bit: u64 = 9223372036854775807;
    let high_bit: u64 = 9223372036854775808;

    (marked(1, false) < marked(2, true))
        && (marked(3, false) <= marked(4, false))
        && (marked(5, true) > marked(6, false))
        && (marked(7, true) >= marked(8, true))
        && negative < zero
        && negative <= zero
        && zero > negative
        && zero >= negative
        && below_high_bit < high_bit
        && below_high_bit <= high_bit
        && high_bit > below_high_bit
        && high_bit >= below_high_bit
}
