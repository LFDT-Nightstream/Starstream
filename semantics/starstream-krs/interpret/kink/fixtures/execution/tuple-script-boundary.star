script fn rotated(input: (u8, bool)) -> (bool, u8) {
    let (value, flag) = input;
    let result: (bool, u8) = (flag, value);
    result
}

script fn nested_tuple(input: (bool, (i16, u32))) -> ((u32, bool), i16) {
    let (flag, (first, second)) = input;
    ((second, flag), first)
}
