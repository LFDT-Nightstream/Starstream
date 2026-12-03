abi Observation {
    event Continued();
}

utxo Foo {
    main fn new() {
        yield();
    }

    fn hidden() {
        resume;
    }

    pub fn close() {
        hidden();
        emit Continued();
    }
}

script fn invoke() {
    Foo::new().close();
}
