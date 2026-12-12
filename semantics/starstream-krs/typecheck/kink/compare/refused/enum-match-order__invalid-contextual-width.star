abi Probe { fn foo(); }
 enum Color { Red, Green, Blue, Yellow(i64, i64), }
fn test(c: Color) -> u8 {
    match c { Color::Red => { 256 }, _ => { 0 }, }
}
