script fn match_integer(x: u8) -> u8 {
    match x + 1 {
        1 => { 10 },
        0xFF => { 20 },
        remaining => { remaining },
    }
}
