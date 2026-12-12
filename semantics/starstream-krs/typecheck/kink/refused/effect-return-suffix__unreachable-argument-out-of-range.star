
abi Foo { effect Hello(value: u8); }
test "Test" { try { return; raise Hello(256); } with Hello(value) { } }
