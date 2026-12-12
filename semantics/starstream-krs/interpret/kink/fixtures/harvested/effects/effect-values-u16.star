
            abi Effects { effect Compute(input: u16) -> u16; fn run(); }
            utxo Raiser {
                main fn new() { yield(Effects); }
                impl Effects { fn run() { let value = raise Compute(65535); } }
            }
            script fn main() {
                let raiser = Raiser::new();
                try { raiser.run(); } with Compute(input) { input }
            }
        