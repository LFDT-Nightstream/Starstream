
            abi Effects { effect Compute(input: u8) -> u8; fn run(); }
            utxo Raiser {
                main fn new() { yield(Effects); }
                impl Effects { fn run() { let value = raise Compute(255); } }
            }
            script fn main() {
                let raiser = Raiser::new();
                try { raiser.run(); } with Compute(input) { input }
            }
        