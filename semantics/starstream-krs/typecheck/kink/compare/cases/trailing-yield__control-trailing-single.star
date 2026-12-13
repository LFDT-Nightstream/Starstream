abi First { fn a(); }
abi Second { fn b(); }
utxo Holder { main fn new() { yield(First,); } impl First { fn a() {} } }
