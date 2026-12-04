contract;

abi IntStep { fn pulse(value: i64); }
abi BoolStep { fn pulse(value: bool); }

utxo Counter {
    main fn new() { yield(IntStep, BoolStep); }
    impl IntStep { fn pulse(value: i64) {} }
    impl BoolStep { fn pulse(value: bool) {} }
}

script fn run() { Counter::new().pulse(true); }
