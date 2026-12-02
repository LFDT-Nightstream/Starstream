contract;
import { Shared as Left } from "./left.star";
import { Shared as Right } from "./right.star";
utxo Holder {
    main fn new() { yield(Right); }
    impl Left {
        fn second() {}
        fn first() {}
    }
}

test "Known unimplemented yield" {
    Holder::new().third();
}
