
        abi Amount {
            fn amount() -> u64;
            fn spend();
            effect Authorize(owner: u64);
            event Observed(value: u64);
        }
        utxo StoredAmount {
            storage {
                let mut balance: u64;
                let mut owner: u64;
            }
            main fn new(pub value: u64, pub recipient: u64) {
                balance = value;
                owner = recipient;
                yield(Amount);
            }
            impl Amount {
                fn amount() -> u64 { return balance; }
                fn spend() {
                    raise Authorize(owner);
                    resume;
                }
            }
        }
        script fn create() { let instance = StoredAmount::new(100, 42); }
        script fn spend(instance: StoredAmount) {
            let value = instance.amount();
            emit Observed(value);
            try {
                instance.spend();
            } with Authorize(owner) {
            }
        }
        script fn denied(instance: StoredAmount) {
            instance.spend();
        }
        