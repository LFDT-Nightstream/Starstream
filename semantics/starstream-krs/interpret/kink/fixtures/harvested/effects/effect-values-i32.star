
            abi Effects { effect Compute(input: i32) -> i32; fn run(); }
            utxo Raiser {
                main fn new() { yield(Effects); }
                impl Effects { fn run() { let value = raise Compute(-7); } }
            }
            script fn main() {
                let raiser = Raiser::new();
                try { raiser.run(); } with Compute(input) { input }
            }
        