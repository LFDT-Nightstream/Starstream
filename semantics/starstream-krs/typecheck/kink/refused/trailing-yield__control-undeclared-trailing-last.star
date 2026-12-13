abi First { fn a(); }
abi Second { fn b(); }
utxo Holder { main fn new() { yield(First, Missing,); } impl First { fn a() {} } }
