abi Foo {
    fn foo();
}

utxo MyUtxo {
    main fn hello_utxo(x: i32) {
        1 + (if (x == 0) {
            2
        } else {
            3
        });
        yield(Foo);
    }

    impl Foo {
        fn foo() {
            resume;
        }
    }
}
