abi Foo {
    effect Hello();
}

script fn main() {
    try {
    } with Hello() {
    }
    raise Hello();
}

test "Raise after scope exit" {
    main()
}
