script fn narrow(input: u8) -> u8 {
    let initial = 250;
    let mut value = initial;
    value = value + input;
    value
}

script fn shadow(input: i16, choose: bool) -> i16 {
    let mut value = input;
    if (choose) {
        let value: i16 = 10;
        value
    } else {
        value = value + 1;
        value
    }
}

script fn later_assignment(input: u16) -> bool {
    let mut value = 1;
    let copy = value;
    value = input;
    copy == value
}

script fn default_integer() -> bool {
    let value = 9223372036854775807;
    value == 9223372036854775807
}

script fn grouped_negation() -> i8 {
    -(127)
}

script fn parameter_shadow(value: i8) -> i8 {
    let value = value + 1;
    value
}

script fn radix_values() -> u16 {
    0xF0 + 0o10 + 0b11
}

script fn signed_radix_min() -> i8 {
    -0x80
}

script fn nested_group() -> i8 {
    -((32 + 1) * 2)
}
