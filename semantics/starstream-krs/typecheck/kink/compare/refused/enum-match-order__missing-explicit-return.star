abi Probe { fn foo(); }
 enum Color { Red, Green, Blue, Yellow(i64, i64), }
fn test(c: Color) -> bool {
    match c { Color::Red => { return 0; }, }
}
