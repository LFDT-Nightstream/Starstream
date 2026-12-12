contract;
import { Shared as Left, Shared as LeftAgain } from "./left.star";
import { Marker as Selected } from "./marker.star";
import { Shared as Right } from "./right.star";

utxo Holder {
    main fn new() {
        yield(Right, Left);
        yield(Selected, LeftAgain);
        yield(Left, Selected, Right);
    }
    pub fn advance() { resume; }
    impl Left {
        fn second() {}
        fn first() {}
    }
    impl Right {
        fn fourth() {}
        fn third() {}
    }
    impl Selected {}
}
