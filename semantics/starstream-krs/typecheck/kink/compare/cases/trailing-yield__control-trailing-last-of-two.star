abi First { fn a(); }
abi Second { fn b(); }
utxo Holder { main fn new() { yield(First, Second,); } impl First { fn a() {} }  impl Second { fn b() {} } }
