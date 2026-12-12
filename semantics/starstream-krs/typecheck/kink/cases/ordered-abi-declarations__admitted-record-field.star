abi A { fn foo(value: i8) -> i64; }
struct View { member: A }
fn transfer(x: Utxo) {
    if x is A {
        let view = View { member: x };
        view.member.foo(7);
    }
}
