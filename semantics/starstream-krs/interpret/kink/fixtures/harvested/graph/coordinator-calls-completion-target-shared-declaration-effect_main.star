contract;

import { effect_leaf } from "./effect_leaf.star";
import { leaf } from "./leaf.star";

import { Ping } from "./effects.star";

script fn effect_main() {
    try {
        effect_leaf(10);
    } with Ping() {
        leaf(20);
    }
}
