
        abi Effects {
            effect Compute(a: u64, b: u64, c: u64) -> u64;
            fn run();
        }
        utxo Raiser {
            storage { let mut answer: u64; }
            main fn new() { answer = 0; yield(Effects); }
            impl Effects {
                fn run() { answer = disclose(raise Compute(4294967298, 7, 9)); }
            }
        }
        script fn main() {
            let raiser = Raiser::new();
            try { raiser.run(); } with Compute(a, b, c) { a }
        }
    