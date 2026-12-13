abi AbiA {
    fn foo() -> i64;
}

abi AbiB {
    fn bar() -> bool;
}

fn test(x: Utxo) {
    if x is AbiA {
        x.foo();
    } else if x is AbiB {
        x.bar();
    }
}
