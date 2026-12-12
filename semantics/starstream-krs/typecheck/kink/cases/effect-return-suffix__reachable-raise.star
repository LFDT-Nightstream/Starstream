
abi Foo { effect Hello(); }
test "Test" { try { raise Hello(); } with Hello() { } }
