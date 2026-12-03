contract;
import { Shared as Left } from "./left.star";
import { Shared as Right } from "./right.star";
utxo Holder {
    main fn new() { yield(Right, Left,); }
    impl Left {
        fn second() {}
        fn first() {}
    }
    impl Right {
        fn fourth() {}
        fn third() {}
    }
}
