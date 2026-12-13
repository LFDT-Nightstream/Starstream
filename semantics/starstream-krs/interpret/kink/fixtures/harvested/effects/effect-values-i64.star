
            abi Effects { effect Compute(input: i64) -> i64; fn run(); }
            utxo Raiser {
                main fn new() { yield(Effects); }
                impl Effects { fn run() { let value = raise Compute(-7); } }
            }
            script fn main() {
                let raiser = Raiser::new();
                try { raiser.run(); } with Compute(input) { input }
            }
        