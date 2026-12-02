abi Probe { fn foo(); }
 enum Color { Red, Green, Blue, Yellow(i64, i64), }
fn test(c: Color) {
    match c { Color::Red => { let x: u8 = 1; if x is Probe { } }, }
}
