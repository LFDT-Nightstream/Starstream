
abi Foo { effect Hello(); }
test "Test" { try { return; raise Hello(1); } with Hello() { } }
