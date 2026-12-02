contract;
import { Marker as Selected } from "./marker.star";
utxo Holder {
    main fn new() { yield(Selected); }
    impl Selected {}
}
