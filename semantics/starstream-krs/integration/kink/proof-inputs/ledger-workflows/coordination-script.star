abi MethodCall { fn accept(value: u64); }
        utxo MethodCallUtxo {
            main fn new(initial: u64) { yield(MethodCall); }
            impl MethodCall { fn accept(pub value: u64) {} }
        }
        script fn example() {
            let instance = MethodCallUtxo::new(55);
            instance.accept(13);
        }
        script fn again(instance: MethodCallUtxo) {
            instance.accept(21);
        }