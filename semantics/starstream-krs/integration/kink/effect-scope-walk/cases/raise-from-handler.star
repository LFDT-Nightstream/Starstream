
abi Effects {
    effect Ping();
    effect Nested();
    effect Other();
    fn ping();
}
utxo Raiser {
    main fn new() { yield(Effects); }
    impl Effects {
        fn ping() {
            try {
                raise Ping();
            } with Other() {
            }
        }
    }
}
script fn main() {
    let raiser = Raiser::new();
    try {
        try {
            raiser.ping();
        } with Ping() {
            raise Nested();
        }
    } with Nested() {
    }
}
