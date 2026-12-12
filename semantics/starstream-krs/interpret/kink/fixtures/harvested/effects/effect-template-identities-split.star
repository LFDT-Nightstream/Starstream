abi Foo {
    effect Hello();
}

script fn main() {
    try {
        raise Hello();
    } with Hello() {
    }
}
