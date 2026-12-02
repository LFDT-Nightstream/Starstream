abi View {
    fn get() -> i64;
    effect Fetch() -> i64;
}

script fn run(u: Utxo) {
    if u is View {
        try {
            raise Fetch();
        } with Fetch() {
            u.get()
        }
    }
}
