contract;

import { effect_leaf } from "./effect_leaf.star";
import { leaf } from "./leaf.star";
import { Ping, ping } from "./effects.star";

script fn effect_main() {
    try {
        ping();
    } with Ping() {
        leaf(11);
    }
    try {
        effect_leaf(10);
    } with Ping() {
        leaf(20);
    }
}
