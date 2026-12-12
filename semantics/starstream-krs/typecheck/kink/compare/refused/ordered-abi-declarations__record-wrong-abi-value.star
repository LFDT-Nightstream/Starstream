abi A { fn foo(value: i8) -> i64; }
abi B { fn foo(value: i8) -> i64; }
struct View { member: A }
fn transfer(x: Utxo) {
    if x is B {
        let view = View { member: x };
    }
}
