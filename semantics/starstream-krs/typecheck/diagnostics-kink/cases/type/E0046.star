abi MyAbi {
    fn foo() -> i64;
}

fn test(x: i64) {
    if x is MyAbi {
        x.foo();
    }
}
