contract;
abi Observations { event Observed(value: i64); }
abi IntStep { fn pulse(value: i64) -> i64; }
abi BoolStep { fn pulse(value: bool) -> i64; }
utxo Counter {
  main fn new() { yield(BoolStep, IntStep); }
  impl IntStep { fn pulse(value: i64) -> i64 { 100 + value } }
  impl BoolStep { fn pulse(value: bool) -> i64 { if (value) { 200 } else { 201 } } }
}
test "nominal ABI dispatch" { emit Observed(Counter::new().pulse(true)); }
