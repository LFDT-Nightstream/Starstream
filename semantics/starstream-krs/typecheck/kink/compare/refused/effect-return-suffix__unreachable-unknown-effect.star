
abi Foo { effect Hello(); }
test "Test" { try { return; raise Missing(); } with Hello() { } }
