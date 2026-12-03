script fn match_integer(x: u8) -> u8 {
    match x + 1 {
        1 => { 10 },
        0xFF => { 20 },
        _ => { 0 },
    }
}

script fn match_bool(value: bool) -> i64 {
    match value {
        true => { 10 },
        false => { 20 },
    }
}
