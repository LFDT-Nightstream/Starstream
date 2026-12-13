
            abi Effects { effect Compute(input: bool) -> bool; fn run(); }
            utxo Raiser {
                main fn new() { yield(Effects); }
                impl Effects { fn run() { let value = raise Compute(true); } }
            }
            script fn main() {
                let raiser = Raiser::new();
                try { raiser.run(); } with Compute(input) { input }
            }
        