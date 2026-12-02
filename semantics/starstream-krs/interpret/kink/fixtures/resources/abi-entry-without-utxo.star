abi Notify {
    fn listen();
}

utxo Listener {
    main fn new() {
        yield(Notify);
    }

    impl Notify {
        fn listen() {
            return;
        }
    }
}

script fn main() {
    let local = 1;
}

test "Call without constructing a listener" {
    main()
}
